import { randomBytes } from 'node:crypto';
import { chmod, open, readFile, readdir, rename, stat, unlink, writeFile } from 'node:fs/promises';
import { homedir } from 'node:os';
import { join } from 'node:path';

export const OAUTH_CLIENT_ID = 'app_EMoamEEZ73f0CkXaXp7hrann';
export const DEFAULT_TOKEN_URL = 'https://auth.openai.com/oauth/token';
export const DEFAULT_USAGE_URL = 'https://chatgpt.com/backend-api/wham/usage';

const TOKEN_CLAIM_PATH = 'https://api.openai.com/auth';
const REFRESH_MARGIN_MS = 60_000;
const REQUEST_TIMEOUT_MS = 12_000;
const AUTH_LOCK_TIMEOUT_MS = 5_000;
const AUTH_LOCK_STALE_MS = 30_000;
const CACHE_TAIL_BYTES = 256 * 1024;
const CACHE_FILE_LIMIT = 12;
const CACHE_MAX_DEPTH = 5;

function defaultCodexHome() {
  const configured = process.env.CODEX_HOME?.trim();
  return configured ? configured : join(homedir(), '.codex');
}

function timeoutSignal(parent, milliseconds) {
  const timeout = AbortSignal.timeout(milliseconds);
  return parent ? AbortSignal.any([parent, timeout]) : timeout;
}

function sleep(milliseconds) {
  return new Promise(resolve => setTimeout(resolve, milliseconds));
}

export function decodeJwtClaims(token) {
  if (typeof token !== 'string') return null;
  const encoded = token.split('.')[1];
  if (!encoded) return null;
  try {
    return JSON.parse(Buffer.from(encoded, 'base64url').toString('utf8'));
  } catch {
    return null;
  }
}

function claimAccountId(token) {
  const auth = decodeJwtClaims(token)?.[TOKEN_CLAIM_PATH];
  const accountId = auth?.chatgpt_account_id;
  return typeof accountId === 'string' ? accountId : '';
}

function tokenExpiresAtMs(token) {
  const exp = decodeJwtClaims(token)?.exp;
  return typeof exp === 'number' && Number.isFinite(exp) ? exp * 1000 : null;
}

function firstFinite(...values) {
  for (const value of values) {
    const number = typeof value === 'number' ? value : Number(value);
    if (Number.isFinite(number)) return number;
  }
  return NaN;
}

function windowOf(usedPercent, minutes, resetsAt) {
  const used = typeof usedPercent === 'number' ? usedPercent : Number(usedPercent);
  const duration = typeof minutes === 'number' ? minutes : Number(minutes);
  const reset = typeof resetsAt === 'number' ? resetsAt : Number(resetsAt);
  if (!Number.isFinite(used) || !Number.isFinite(duration) || duration <= 0) return null;
  return {
    remaining: Math.max(0, Math.min(100, 100 - used)),
    minutes: duration,
    resetsAt: Number.isFinite(reset) && reset > 0 ? Math.floor(reset) : null,
  };
}

function whamWindow(window) {
  if (!window || typeof window !== 'object') return null;
  const seconds = firstFinite(window.limit_window_seconds);
  const minutes = Number.isFinite(seconds) && seconds > 0
    ? Math.max(1, Math.round(seconds / 60))
    : firstFinite(window.limit_window_minutes, window.window_minutes);
  return windowOf(window.used_percent, minutes, firstFinite(window.reset_at, window.resets_at));
}

function legacyWindow(window) {
  if (!window || typeof window !== 'object') return null;
  return windowOf(
    firstFinite(window.usedPercent, window.used_percent),
    firstFinite(window.windowDurationMins, window.window_minutes),
    firstFinite(window.resetsAt, window.resets_at),
  );
}

export function usageWindows(result) {
  if (!result || typeof result !== 'object') return [];
  const limit = result.rate_limit ?? result.rateLimitsByLimitId?.codex ?? result.rateLimits;
  if (!limit || typeof limit !== 'object') return [];
  const windows = [];
  if ('primary_window' in limit || 'secondary_window' in limit) {
    windows.push(whamWindow(limit.primary_window), whamWindow(limit.secondary_window));
  } else {
    windows.push(legacyWindow(limit.primary), legacyWindow(limit.secondary));
  }
  return windows.filter(Boolean).sort((a, b) => a.minutes - b.minutes);
}

async function readAuthState(file) {
  let text;
  try {
    text = await readFile(file, 'utf8');
  } catch (error) {
    return { kind: error?.code === 'ENOENT' ? 'missing' : 'error' };
  }
  let doc;
  try {
    doc = JSON.parse(text);
  } catch {
    return { kind: 'invalid' };
  }
  if (!doc || typeof doc !== 'object' || Array.isArray(doc)) return { kind: 'invalid' };
  const tokens = doc.tokens && typeof doc.tokens === 'object' ? doc.tokens : {};
  const access = typeof tokens.access_token === 'string' ? tokens.access_token : '';
  const refresh = typeof tokens.refresh_token === 'string' ? tokens.refresh_token : '';
  const accountId = (typeof tokens.account_id === 'string' && tokens.account_id)
    || claimAccountId(access)
    || '';
  const mode = typeof doc.auth_mode === 'string' ? doc.auth_mode : '';
  const chatgpt = !mode || mode === 'chatgpt' || mode === 'chatgptAuthTokens';
  return {
    kind: 'ok',
    doc,
    mode,
    chatgpt,
    access,
    refresh,
    accountId,
    expiresAtMs: tokenExpiresAtMs(access),
  };
}

function needsRefresh(auth, now) {
  if (!auth.access) return true;
  return auth.expiresAtMs !== null && auth.expiresAtMs <= now + REFRESH_MARGIN_MS;
}

function failureStatus(kind) {
  return kind === 'login' ? 'login' : 'unavailable';
}

async function acquireLock(lockPath) {
  const deadline = Date.now() + AUTH_LOCK_TIMEOUT_MS;
  while (true) {
    try {
      const handle = await open(lockPath, 'wx', 0o600);
      try {
        await handle.writeFile(`${process.pid} ${Date.now()}\n`);
      } catch {
        // The lock is already held; its PID hint is best-effort only.
      }
      await handle.close();
      return async () => {
        try {
          await unlink(lockPath);
        } catch {
          // Another process may have cleaned up a stale lock.
        }
      };
    } catch (error) {
      if (error?.code !== 'EEXIST') throw error;
      try {
        const info = await stat(lockPath);
        if (Date.now() - info.mtimeMs > AUTH_LOCK_STALE_MS) {
          try {
            await unlink(lockPath);
          } catch {
            // A racing cleaner already removed it.
          }
          continue;
        }
      } catch (statError) {
        if (statError?.code === 'ENOENT') continue;
      }
      if (Date.now() >= deadline) throw new Error('Timed out waiting for the Codex auth lock');
      await sleep(25 + Math.random() * 35);
    }
  }
}

async function requestTokenRefresh(auth, options) {
  let response;
  try {
    response = await options.fetch(options.tokenUrl, {
      method: 'POST',
      headers: {
        accept: 'application/json',
        'content-type': 'application/x-www-form-urlencoded',
      },
      body: new URLSearchParams({
        grant_type: 'refresh_token',
        refresh_token: auth.refresh,
        client_id: OAUTH_CLIENT_ID,
      }),
      signal: timeoutSignal(options.signal, REQUEST_TIMEOUT_MS),
    });
  } catch {
    return { status: 'unavailable' };
  }
  let payload = null;
  try {
    payload = await response.json();
  } catch {
    // A non-JSON error body still reports the HTTP status below.
  }
  if (!response.ok) {
    if (response.status === 400 || response.status === 401 || response.status === 403) {
      return {
        status: 'login',
        reason: typeof payload?.error === 'string' ? payload.error : 'refresh_rejected',
      };
    }
    return { status: 'unavailable' };
  }
  const access = typeof payload?.access_token === 'string' ? payload.access_token : '';
  if (!access) return { status: 'unavailable' };
  return {
    status: 'refreshed',
    access,
    refresh: typeof payload?.refresh_token === 'string' && payload.refresh_token
      ? payload.refresh_token
      : auth.refresh,
    idToken: typeof payload?.id_token === 'string' ? payload.id_token : undefined,
  };
}

async function writeAuthDocument(file, doc) {
  let mode = 0o600;
  try {
    const info = await stat(file);
    mode = info.mode & 0o777;
  } catch {
    // A fresh auth file stays private to the user.
  }
  const temporary = `${file}.${process.pid}.${randomBytes(6).toString('hex')}.tmp`;
  try {
    await writeFile(temporary, JSON.stringify(doc, null, 2) + '\n', { mode, flag: 'wx' });
    await chmod(temporary, mode);
    await rename(temporary, file);
  } catch (error) {
    try {
      await unlink(temporary);
    } catch {
      // The temporary file may never have been created.
    }
    throw error;
  }
}

async function ensureAuth(options, request = {}) {
  const { forceRefresh = false, rejectedAccess = '' } = request;
  const file = join(options.codexHome, 'auth.json');
  const initial = await readAuthState(file);
  if (initial.kind !== 'ok') return { status: failureStatus(initial.kind === 'error' ? 'error' : 'login') };
  if (!initial.chatgpt) return { status: 'login' };
  const now = options.now();
  if (!forceRefresh && !needsRefresh(initial, now)) return { status: 'ok', auth: initial };
  if (forceRefresh && initial.access && initial.access !== rejectedAccess && !needsRefresh(initial, now)) {
    return { status: 'ok', auth: initial };
  }
  if (!initial.refresh) return { status: 'login' };

  const lockPath = join(options.codexHome, '.dsh-codex-usage-auth.lock');
  let release;
  try {
    release = await acquireLock(lockPath);
  } catch {
    return { status: 'unavailable' };
  }
  try {
    const latest = await readAuthState(file);
    if (latest.kind !== 'ok') return { status: failureStatus(latest.kind === 'error' ? 'error' : 'login') };
    if (!latest.chatgpt) return { status: 'login' };
    const latestNow = options.now();
    if (latest.access && latest.access !== rejectedAccess && !needsRefresh(latest, latestNow)) {
      return { status: 'ok', auth: latest };
    }
    if (!latest.refresh) return { status: 'login' };

    const refreshed = await requestTokenRefresh(latest, options);
    if (refreshed.status !== 'refreshed') {
      if (refreshed.status === 'login') {
        const raced = await readAuthState(file);
        if (raced.kind === 'ok' && raced.chatgpt && raced.access
          && raced.refresh !== latest.refresh && !needsRefresh(raced, options.now())) {
          return { status: 'ok', auth: raced };
        }
      }
      return refreshed;
    }

    const beforeWrite = await readAuthState(file);
    if (beforeWrite.kind === 'ok' && beforeWrite.chatgpt && beforeWrite.access
      && beforeWrite.refresh && beforeWrite.refresh !== latest.refresh
      && !needsRefresh(beforeWrite, options.now())) {
      return { status: 'ok', auth: beforeWrite };
    }
    const baseDoc = beforeWrite.kind === 'ok' ? beforeWrite.doc : latest.doc;
    const baseTokens = baseDoc.tokens && typeof baseDoc.tokens === 'object' ? baseDoc.tokens : {};
    const accountId = (typeof baseTokens.account_id === 'string' && baseTokens.account_id)
      || latest.accountId
      || claimAccountId(refreshed.access)
      || '';
    const doc = {
      ...baseDoc,
      auth_mode: typeof baseDoc.auth_mode === 'string' && baseDoc.auth_mode ? baseDoc.auth_mode : 'chatgpt',
      tokens: {
        ...baseTokens,
        access_token: refreshed.access,
        refresh_token: refreshed.refresh,
        ...(refreshed.idToken ? { id_token: refreshed.idToken } : {}),
        ...(accountId ? { account_id: accountId } : {}),
      },
      last_refresh: new Date(options.now()).toISOString(),
    };
    await writeAuthDocument(file, doc);
    return {
      status: 'ok',
      auth: {
        kind: 'ok',
        doc,
        mode: doc.auth_mode,
        chatgpt: true,
        access: refreshed.access,
        refresh: refreshed.refresh,
        accountId,
        expiresAtMs: tokenExpiresAtMs(refreshed.access),
      },
    };
  } catch {
    return { status: 'unavailable' };
  } finally {
    await release();
  }
}

async function requestUsage(auth, options) {
  const headers = {
    accept: 'application/json',
    authorization: `Bearer ${auth.access}`,
    originator: 'codex_cli_rs',
    'user-agent': 'dsh-codex-usage/1.1.0',
  };
  if (auth.accountId) headers['chatgpt-account-id'] = auth.accountId;
  try {
    const response = await options.fetch(options.usageUrl, {
      method: 'GET',
      headers,
      signal: timeoutSignal(options.signal, REQUEST_TIMEOUT_MS),
    });
    if (response.status === 401) return { kind: 'unauthorized' };
    if (!response.ok) return { kind: 'unavailable' };
    let payload;
    try {
      payload = await response.json();
    } catch {
      return { kind: 'invalid' };
    }
    return { kind: 'ok', windows: usageWindows(payload) };
  } catch {
    return { kind: 'network' };
  }
}

async function collectSessionFiles(directory, files, signal, depth = 0) {
  if (depth > CACHE_MAX_DEPTH || signal?.aborted) return;
  let entries;
  try {
    entries = await readdir(directory, { withFileTypes: true });
  } catch {
    return;
  }
  for (const entry of entries) {
    if (signal?.aborted) return;
    const path = join(directory, entry.name);
    if (entry.isDirectory()) {
      await collectSessionFiles(path, files, signal, depth + 1);
    } else if (entry.isFile() && entry.name.endsWith('.jsonl')) {
      try {
        const info = await stat(path);
        files.push({ path, mtimeMs: info.mtimeMs });
      } catch {
        // A session removed mid-scan is simply skipped.
      }
    }
  }
}

function eventTimestamp(event, fallback) {
  const timestamp = typeof event?.timestamp === 'string' ? Date.parse(event.timestamp) : NaN;
  return Number.isFinite(timestamp) ? timestamp : fallback;
}

async function readLatestSnapshot(file, fallbackTimestamp) {
  let handle;
  try {
    handle = await open(file, 'r');
    const info = await handle.stat();
    if (!info.isFile() || info.size === 0) return null;
    const length = Math.min(info.size, CACHE_TAIL_BYTES);
    const buffer = Buffer.alloc(length);
    const { bytesRead } = await handle.read(buffer, 0, length, info.size - length);
    const lines = buffer.toString('utf8', 0, bytesRead).split('\n');
    if (info.size > length) lines.shift();
    for (let index = lines.length - 1; index >= 0; index -= 1) {
      const line = lines[index].trim();
      if (!line || !line.includes('rate_limits')) continue;
      let event;
      try {
        event = JSON.parse(line);
      } catch {
        continue;
      }
      const rateLimits = event?.payload?.rate_limits
        ?? event?.payload?.info?.rate_limits
        ?? event?.rate_limits;
      if (!rateLimits || typeof rateLimits !== 'object') continue;
      if (rateLimits.limit_id && rateLimits.limit_id !== 'codex') continue;
      const windows = usageWindows({ rateLimits });
      if (!windows.length) continue;
      return { windows, checkedAt: eventTimestamp(event, fallbackTimestamp) };
    }
    return null;
  } catch {
    return null;
  } finally {
    try {
      await handle?.close();
    } catch {
      // Closing an already-failed handle is not actionable.
    }
  }
}

async function readCachedUsage(options, signal) {
  const files = [];
  await collectSessionFiles(join(options.codexHome, 'sessions'), files, signal);
  await collectSessionFiles(join(options.codexHome, 'archived_sessions'), files, signal);
  files.sort((left, right) => right.mtimeMs - left.mtimeMs);
  for (const file of files.slice(0, CACHE_FILE_LIMIT)) {
    if (signal?.aborted) return null;
    const snapshot = await readLatestSnapshot(file.path, file.mtimeMs);
    if (snapshot) return snapshot;
  }
  return null;
}

export function createCodexUsageReader(options = {}) {
  const fetchImpl = options.fetch ?? globalThis.fetch;
  if (typeof fetchImpl !== 'function') throw new TypeError('A fetch implementation is required');
  const settings = {
    codexHome: options.codexHome ?? defaultCodexHome(),
    fetch: fetchImpl,
    now: options.now ?? (() => Date.now()),
    tokenUrl: options.tokenUrl ?? DEFAULT_TOKEN_URL,
    usageUrl: options.usageUrl ?? DEFAULT_USAGE_URL,
    cache: options.cache ?? true,
  };
  async function cachedOrUnavailable(signal) {
    if (settings.cache) {
      const cached = await readCachedUsage(settings, signal);
      if (cached) {
        return { status: 'ok', windows: cached.windows, checkedAt: cached.checkedAt, stale: true };
      }
    }
    return { status: 'unavailable' };
  }
  async function read(signal) {
    if (signal?.aborted) return { status: 'unavailable' };
    const request = { ...settings, signal };
    const auth = await ensureAuth(request);
    if (auth.status === 'login') return { status: 'login' };
    if (auth.status !== 'ok') return cachedOrUnavailable(signal);
    let usage = await requestUsage(auth.auth, request);
    if (usage.kind === 'unauthorized') {
      const refreshed = await ensureAuth(request, { forceRefresh: true, rejectedAccess: auth.auth.access });
      if (refreshed.status === 'login') return { status: 'login' };
      if (refreshed.status !== 'ok') return cachedOrUnavailable(signal);
      usage = await requestUsage(refreshed.auth, request);
      if (usage.kind === 'unauthorized') return { status: 'login' };
    }
    if (usage.kind === 'ok') {
      if (!usage.windows.length) return { status: 'no-limits' };
      return { status: 'ok', windows: usage.windows, checkedAt: settings.now() };
    }
    return cachedOrUnavailable(signal);
  }
  return { read };
}

export async function readCodexUsage(signal, options = {}) {
  return createCodexUsageReader(options).read(signal);
}
