import { execFileSync } from "node:child_process";
import {
  copyFileSync,
  existsSync,
  lstatSync,
  mkdirSync,
  mkdtempSync,
  readFileSync,
  realpathSync,
  renameSync,
  rmdirSync,
  writeFileSync,
} from "node:fs";
import { homedir } from "node:os";
import { join, resolve } from "node:path";
import { parseArgs } from "node:util";
import { Schema } from "effect";
import { dshCommand } from "./dsh-command.ts";

const root = resolve(import.meta.dirname, "..");
const templates = ["web", "headless", "acp", "sdk", "sdk-minimal"] as const;

/** Templates this repository owns instead of the DSH distribution. */
const localTemplates = ["tui"] as const;

const localTemplateSkeleton = {
  packageJson: {
    name: "dsh-profile-tui",
    private: true,
    dependencies: {},
    dsh: { profile: { bundles: ["@deepseek-ai/dsh-base"] } },
  },
  cordis: "[]\n",
  workspace: "packages:\n  - .\n\nnodeLinker: hoisted\nautoInstallPeers: false\n",
};

const profileName = /^[a-z0-9][a-z0-9-]{0,63}$/;

const descriptor = Schema.Struct({
  template: Schema.Literals([...templates, ...localTemplates]),
  plugins: Schema.Array(Schema.String.check(Schema.isPattern(profileName))),
});

const pluginManifest = Schema.Struct({
  name: Schema.String,
  dsh: Schema.Struct({
    bundle: Schema.Struct({ patch: Schema.Union([Schema.String, Schema.Array(Schema.String)]) }),
  }),
});

const usage = "npm run restore -- <saved-profile> [--target <installed-profile>] [--override]";

function samePath(left: string, right: string): boolean {
  return (
    (existsSync(left) ? realpathSync(left) : resolve(left)) ===
    (existsSync(right) ? realpathSync(right) : resolve(right))
  );
}

function checkDesktopStopped(home: string): void {
  const conventionalHome = join(homedir(), ".dsh");
  const activeDir = process.env.DSH_PROFILE_DIR;

  if (
    !samePath(home, conventionalHome) &&
    !(activeDir && samePath(join(home, "profiles", "desktop"), activeDir))
  )
    return;

  const commands = execFileSync("/bin/ps", ["-axo", "comm="], { encoding: "utf8" });

  if (
    commands
      .split("\n")
      .some((command) => command.trimEnd().endsWith("/Contents/MacOS/DeepSeek Harness"))
  ) {
    throw new Error(
      "Fully quit DeepSeek Harness Desktop before replacing its profile. Run this from an external terminal.",
    );
  }
}

function runDsh(home: string, args: string[], quiet = false): void {
  execFileSync(dshCommand, args, {
    env: { ...process.env, DSH_HOME: home },
    stdio: ["ignore", quiet ? "ignore" : "inherit", "inherit"],
  });
}

function restore(source: string, target: string, override: boolean): void {
  if (!profileName.test(source) || !profileName.test(target)) {
    throw new Error(
      "Profile names must use lowercase letters, digits or hyphens (up to 64 characters).",
    );
  }

  const defaults: readonly string[] = templates;
  const isDefault = target === "desktop" || defaults.includes(target);
  const home = resolve(process.env.DSH_HOME || join(homedir(), ".dsh"));
  const profiles = join(home, "profiles");
  const destination = join(profiles, target);
  const existing = lstatSync(destination, { throwIfNoEntry: false });

  if ((isDefault || existing) && !override)
    throw new Error(
      `Profile '${target}' is built-in or already exists; pass --override to replace it.`,
    );

  if (existing && !existing.isDirectory())
    throw new Error(`Not a profile directory: ${destination}`);

  const dir = join(root, "profiles", source);
  const patch = join(dir, "cordis.patch.yml");

  const { template, plugins } = Schema.decodeUnknownSync(descriptor)(
    JSON.parse(readFileSync(join(dir, "profile.json"), "utf8")),
  );

  const isLocalTemplate = localTemplates.some((name) => name === template);

  if (isDefault && template !== (target === "desktop" ? "web" : target)) {
    throw new Error(`The '${target}' target cannot use the '${template}' template.`);
  }

  if (!readFileSync(patch, "utf8").trim())
    throw new Error(`The profile patch is empty; use [] for no overrides: ${patch}`);

  const packages = plugins.map((name) => {
    const path = join(root, "plugins", name);

    const manifest = Schema.decodeUnknownSync(pluginManifest)(
      JSON.parse(readFileSync(join(path, "package.json"), "utf8")),
    );

    return { path, name: manifest.name };
  });

  if (target === "desktop") checkDesktopStopped(home);

  runDsh(home, ["--version"], true);
  mkdirSync(profiles, { recursive: true, mode: 0o700 });

  const lock = join(profiles, `.${target}.restore-lock`);

  mkdirSync(lock, { mode: 0o700 });

  try {
    const current = lstatSync(destination, { throwIfNoEntry: false });

    if (current && (!override || !current.isDirectory()))
      throw new Error(`Target changed before restore: ${destination}`);

    const backup = current ? mkdtempSync(join(profiles, `.restore-${target}-`)) : undefined;
    const previous = backup ? join(backup, "previous") : undefined;

    if (previous) renameSync(destination, previous);

    try {
      if (target === "desktop") {
        const seed = join(root, "tools", "desktop");

        mkdirSync(destination, { mode: 0o700 });

        for (const name of ["package.json", "cordis.yml", "pnpm-workspace.yaml"]) {
          copyFileSync(join(seed, name), join(destination, name));
        }
      } else if (isLocalTemplate) {
        mkdirSync(destination, { mode: 0o700 });
        writeFileSync(
          join(destination, "package.json"),
          JSON.stringify(localTemplateSkeleton.packageJson, null, 2) + "\n",
        );
        writeFileSync(join(destination, "cordis.yml"), localTemplateSkeleton.cordis);
        writeFileSync(join(destination, "pnpm-workspace.yaml"), localTemplateSkeleton.workspace);
      } else {
        const args = ["--profile", target, "--dump-default-config"];

        if (!isDefault) args.push("--from-default-profile", template);

        runDsh(home, args, true);
      }

      for (const plugin of packages)
        runDsh(home, ["plugin", "--profile", target, "add", `link:${plugin.path}`]);

      const installed = Schema.decodeUnknownSync(
        Schema.Struct({
          dsh: Schema.Struct({ profile: Schema.Struct({ bundles: Schema.Array(Schema.String) }) }),
        }),
      )(JSON.parse(readFileSync(join(destination, "package.json"), "utf8")));

      for (const plugin of packages) {
        if (!installed.dsh.profile.bundles.includes(plugin.name))
          throw new Error(`Plugin bundle was not enabled: ${plugin.name}`);
      }

      copyFileSync(patch, join(destination, "cordis.patch.yml"));

      if (target !== "desktop") runDsh(home, ["--profile", target, "--dump-config"], true);
    } catch (error) {
      const recovery = backup ?? mkdtempSync(join(profiles, `.restore-${target}-`));

      console.error(`Restore failed; recovery directory: ${recovery}`);

      if (lstatSync(destination, { throwIfNoEntry: false }))
        renameSync(destination, join(recovery, "failed"));

      if (previous) renameSync(previous, destination);
      throw error;
    }

    console.log(`Restored '${source}' as '${target}': ${destination}`);

    if (previous) console.log(`Previous profile: ${previous}`);
  } finally {
    rmdirSync(lock);
  }
}

try {
  const { positionals, values } = parseArgs({
    allowPositionals: true,
    options: {
      help: { type: "boolean", short: "h" },
      target: { type: "string" },
      override: { type: "boolean" },
    },
  });

  if (values.help) console.log(usage);
  else {
    const [source, extra] = positionals;

    if (!source || extra !== undefined) throw new Error(usage);

    restore(source, values.target ?? source, values.override ?? false);
  }
} catch (error) {
  console.error(error instanceof Error ? error.message : String(error));
  process.exitCode = 1;
}
