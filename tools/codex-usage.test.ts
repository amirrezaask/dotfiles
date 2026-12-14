import assert from "node:assert/strict";
import {
  chmodSync,
  existsSync,
  mkdirSync,
  mkdtempDisposableSync,
  readFileSync,
  statSync,
  writeFileSync,
} from "node:fs";
import { tmpdir } from "node:os";
import { join } from "node:path";
import { test } from "node:test";
import {
  DEFAULT_TOKEN_URL,
  DEFAULT_USAGE_URL,
  createCodexUsageReader,
  readCodexUsage,
  usageWindows,
} from "../plugins/dsh-codex-usage/codex.js";

function jwt(expSeconds: number, accountId = "acct-1"): string {
  const header = Buffer.from(JSON.stringify({ alg: "none", typ: "JWT" })).toString("base64url");

  const payload = Buffer.from(
    JSON.stringify({
      exp: expSeconds,
      "https://api.openai.com/auth": { chatgpt_account_id: accountId },
    }),
  ).toString("base64url");

  return `${header}.${payload}.sig`;
}

function writeAuth(home: string, accessToken: string, refreshToken: string): string {
  const file = join(home, "auth.json");
  writeFileSync(
    file,
    JSON.stringify({
      auth_mode: "chatgpt",
      OPENAI_API_KEY: null,
      tokens: {
        access_token: accessToken,
        refresh_token: refreshToken,
        id_token: "old-id",
        oauth_provenance: { issuer: "https://auth.openai.com", client_id: "test" },
        login_owner_id: "owner-1",
        account_id: "acct-1",
      },
      last_refresh: "old",
      custom_field: ["keep"],
    }),
    { mode: 0o600 },
  );
  chmodSync(file, 0o600);

  return file;
}

function usageBody(usedPercent: number, seconds = 18_000, resetAt = 1_900_000_000): Response {
  return Response.json({
    rate_limit: {
      primary_window: {
        used_percent: usedPercent,
        limit_window_seconds: seconds,
        reset_at: resetAt,
      },
      secondary_window: null,
    },
  });
}

test("normalizes wham and legacy usage windows", () => {
  const wham = usageWindows({
    rate_limit: {
      primary_window: { used_percent: 25, limit_window_seconds: 18_000, reset_at: 2000 },
      secondary_window: { used_percent: 40, limit_window_seconds: 604_800, reset_at: 3000 },
    },
  });

  assert.deepEqual(wham, [
    { remaining: 75, minutes: 300, resetsAt: 2000 },
    { remaining: 60, minutes: 10_080, resetsAt: 3000 },
  ]);

  const legacy = usageWindows({
    rateLimits: { primary: { usedPercent: 10, windowDurationMins: 300, resetsAt: 100 } },
  });

  assert.deepEqual(legacy, [{ remaining: 90, minutes: 300, resetsAt: 100 }]);
});

test("reads usage directly with a valid auth.json token", async () => {
  using workspace = mkdtempDisposableSync(join(tmpdir(), "dsh-codex-usage-"));
  const now = Date.UTC(2026, 11, 14, 12, 0, 0);
  const access = jwt(Math.floor(now / 1000) + 3600);
  const requests: Array<{ url: string; init: RequestInit }> = [];

  writeAuth(workspace.path, access, "rt-1");

  const result = await readCodexUsage(undefined, {
    codexHome: workspace.path,
    now: () => now,
    cache: false,
    fetch: async (url, init) => {
      requests.push({ url: String(url), init });

      return usageBody(25);
    },
  });

  assert.equal(result.status, "ok");
  assert.equal(result.checkedAt, now);
  assert.deepEqual(result.windows, [{ remaining: 75, minutes: 300, resetsAt: 1_900_000_000 }]);
  assert.equal(requests.length, 1);
  assert.equal(requests[0].url, DEFAULT_USAGE_URL);
  assert.equal(requests[0].init.headers.authorization, `Bearer ${access}`);
  assert.equal(requests[0].init.headers["chatgpt-account-id"], "acct-1");
});

test("refreshes an expired token and preserves auth.json fields", async () => {
  using workspace = mkdtempDisposableSync(join(tmpdir(), "dsh-codex-usage-"));
  const now = Date.UTC(2026, 11, 14, 12, 0, 0);
  const expired = jwt(Math.floor(now / 1000) - 60);
  const fresh = jwt(Math.floor(now / 1000) + 3600);
  const file = writeAuth(workspace.path, expired, "rt-1");
  const requests: Array<{ url: string; init: RequestInit }> = [];

  const result = await readCodexUsage(undefined, {
    codexHome: workspace.path,
    now: () => now,
    cache: false,
    fetch: async (url, init) => {
      const target = String(url);
      requests.push({ url: target, init });

      if (target === DEFAULT_TOKEN_URL) {
        assert.equal(init.method, "POST");
        assert.match(String(init.body), /grant_type=refresh_token/);
        assert.match(String(init.body), /refresh_token=rt-1/);

        return Response.json({
          access_token: fresh,
          refresh_token: "rt-2",
          id_token: "new-id",
          expires_in: 3600,
        });
      }

      return usageBody(50);
    },
  });

  assert.equal(result.status, "ok");
  assert.equal(requests.length, 2);
  assert.equal(requests[1].init.headers.authorization, `Bearer ${fresh}`);

  const saved = JSON.parse(readFileSync(file, "utf8"));

  assert.equal(saved.tokens.access_token, fresh);
  assert.equal(saved.tokens.refresh_token, "rt-2");
  assert.equal(saved.tokens.id_token, "new-id");
  assert.equal(saved.tokens.oauth_provenance.issuer, "https://auth.openai.com");
  assert.equal(saved.tokens.login_owner_id, "owner-1");
  assert.deepEqual(saved.custom_field, ["keep"]);
  assert.equal(saved.last_refresh, new Date(now).toISOString());
  assert.equal(statSync(file).mode & 0o777, 0o600);
  assert.equal(existsSync(join(workspace.path, ".dsh-codex-usage-auth.lock")), false);
});

test("retries once after a 401 by refreshing the token", async () => {
  using workspace = mkdtempDisposableSync(join(tmpdir(), "dsh-codex-usage-"));
  const now = Date.UTC(2026, 11, 14, 12, 0, 0);
  const access = jwt(Math.floor(now / 1000) + 3600);
  const fresh = jwt(Math.floor(now / 1000) + 7200);
  const file = writeAuth(workspace.path, access, "rt-1");
  let usageCalls = 0;
  let refreshCalls = 0;

  const result = await readCodexUsage(undefined, {
    codexHome: workspace.path,
    now: () => now,
    cache: false,
    fetch: async (url, init) => {
      if (String(url) === DEFAULT_TOKEN_URL) {
        refreshCalls += 1;

        return Response.json({ access_token: fresh, refresh_token: "rt-2", expires_in: 3600 });
      }

      usageCalls += 1;

      if (init.headers.authorization === `Bearer ${access}`) {
        return new Response("unauthorized", { status: 401 });
      }

      assert.equal(init.headers.authorization, `Bearer ${fresh}`);

      return usageBody(5);
    },
  });

  assert.equal(result.status, "ok");
  assert.equal(refreshCalls, 1);
  assert.equal(usageCalls, 2);
  assert.equal(JSON.parse(readFileSync(file, "utf8")).tokens.access_token, fresh);
});

test("reports login when the refresh token is rejected", async () => {
  using workspace = mkdtempDisposableSync(join(tmpdir(), "dsh-codex-usage-"));
  const now = Date.UTC(2026, 11, 14, 12, 0, 0);
  const expired = jwt(Math.floor(now / 1000) - 60);
  const file = writeAuth(workspace.path, expired, "rt-1");
  const before = readFileSync(file, "utf8");
  let usageCalls = 0;

  const result = await readCodexUsage(undefined, {
    codexHome: workspace.path,
    now: () => now,
    cache: false,
    fetch: async (url) => {
      if (String(url) === DEFAULT_TOKEN_URL) {
        return Response.json({ error: "invalid_grant" }, { status: 400 });
      }

      usageCalls += 1;

      return usageBody(25);
    },
  });

  assert.equal(result.status, "login");
  assert.equal(usageCalls, 0);
  assert.equal(readFileSync(file, "utf8"), before);
});

test("reports login without network access when auth.json is missing", async () => {
  using workspace = mkdtempDisposableSync(join(tmpdir(), "dsh-codex-usage-"));
  let calls = 0;

  const result = await readCodexUsage(undefined, {
    codexHome: workspace.path,
    cache: false,
    fetch: async () => {
      calls += 1;

      return usageBody(25);
    },
  });

  assert.equal(result.status, "login");
  assert.equal(calls, 0);
});

test("falls back to the newest cached Codex session snapshot", async () => {
  using workspace = mkdtempDisposableSync(join(tmpdir(), "dsh-codex-usage-"));
  const now = Date.UTC(2026, 11, 14, 12, 0, 0);
  const access = jwt(Math.floor(now / 1000) + 3600);
  const sessionDirectory = join(workspace.path, "sessions/2026/12/12");
  const timestamp = "2026-12-12T16:46:31.149Z";

  writeAuth(workspace.path, access, "rt-1");
  mkdirSync(sessionDirectory, { recursive: true });
  writeFileSync(
    join(sessionDirectory, "rollout-test.jsonl"),
    [
      JSON.stringify({ timestamp: "2026-12-12T16:40:00.000Z", payload: { type: "token_count" } }),
      JSON.stringify({
        timestamp,
        type: "event_msg",
        payload: {
          type: "token_count",
          rate_limits: {
            limit_id: "codex",
            primary: { used_percent: 25, window_minutes: 10_080, resets_at: 1_797_669_900 },
            secondary: null,
          },
        },
      }),
    ].join("\n") + "\n",
  );

  const result = await readCodexUsage(undefined, {
    codexHome: workspace.path,
    now: () => now,
    fetch: async () => new Response("not found", { status: 404 }),
  });

  assert.equal(result.status, "ok");
  assert.equal(result.stale, true);
  assert.equal(result.checkedAt, Date.parse(timestamp));
  assert.deepEqual(result.windows, [{ remaining: 75, minutes: 10_080, resetsAt: 1_797_669_900 }]);
});

test("shares one refresh across concurrent readers", async () => {
  using workspace = mkdtempDisposableSync(join(tmpdir(), "dsh-codex-usage-"));
  const now = Date.UTC(2026, 11, 14, 12, 0, 0);
  const expired = jwt(Math.floor(now / 1000) - 60);
  const fresh = jwt(Math.floor(now / 1000) + 3600);
  const file = writeAuth(workspace.path, expired, "rt-1");
  let refreshCalls = 0;

  const reader = createCodexUsageReader({
    codexHome: workspace.path,
    now: () => now,
    cache: false,
    fetch: async (url) => {
      if (String(url) === DEFAULT_TOKEN_URL) {
        refreshCalls += 1;
        await new Promise((resolve) => setTimeout(resolve, 30));

        return Response.json({ access_token: fresh, refresh_token: "rt-2", expires_in: 3600 });
      }

      return usageBody(10);
    },
  });

  const [first, second] = await Promise.all([reader.read(), reader.read()]);

  assert.equal(first.status, "ok");
  assert.equal(second.status, "ok");
  assert.equal(refreshCalls, 1);
  assert.equal(JSON.parse(readFileSync(file, "utf8")).tokens.refresh_token, "rt-2");
});
