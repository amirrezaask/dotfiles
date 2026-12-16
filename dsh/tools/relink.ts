import {
  existsSync,
  lstatSync,
  readFileSync,
  readdirSync,
  readlinkSync,
  renameSync,
  symlinkSync,
  writeFileSync,
} from "node:fs";
import { homedir } from "node:os";
import { dirname, join, relative, resolve } from "node:path";

// Migrate only known local plugins, without replacing profiles or changing providers.
const profiles = join(process.env.DSH_HOME || join(homedir(), ".dsh"), "profiles");
const plugins = resolve(import.meta.dirname, "../plugins");
const old = join(homedir(), "dev/amirreza-dsh/plugins");
const check = process.argv.includes("--check");

const available = readdirSync(plugins).filter((name) =>
  existsSync(join(plugins, name, "package.json")),
);

for (const entry of existsSync(profiles) ? readdirSync(profiles, { withFileTypes: true }) : []) {
  if (!entry.isDirectory() || entry.name.startsWith(".")) continue;
  const profile = join(profiles, entry.name);
  const local = join(profile, "node_modules/@local");

  if (
    ["node_modules", "node_modules/@local", "node_modules/.pnpm"].some((dir) =>
      lstatSync(join(profile, dir), { throwIfNoEntry: false })?.isSymbolicLink(),
    )
  )
    continue;

  for (const file of ["package.json", "pnpm-lock.yaml", "node_modules/.pnpm/lock.yaml"]) {
    const path = join(profile, file);

    if (!lstatSync(path, { throwIfNoEntry: false })?.isFile()) continue;
    const source = readFileSync(path, "utf8");

    const updated = source.replace(/link:([^"'\s]+)/g, (spec: string, target: string) => {
      const name = relative(old, resolve(profile, target));

      if (!available.includes(name)) return spec;
      const dest = join(plugins, name);

      return "link:" + (target.startsWith("/") ? dest : relative(profile, dest));
    });

    if (source === updated) continue;
    console.log("update plugin paths", path);

    if (check) process.exitCode = 1;
    else writeFileSync(path, updated);
  }

  for (const name of existsSync(local) ? readdirSync(local) : []) {
    const path = join(local, name);

    if (
      !lstatSync(path).isSymbolicLink() ||
      resolve(dirname(path), readlinkSync(path)) !== join(old, name)
    )
      continue;

    if (!available.includes(name)) {
      console.warn("Unavailable legacy plugin, kept existing link:", path);

      if (check) process.exitCode = 1;
      continue;
    }

    console.log("relink", path);

    if (check) process.exitCode = 1;
    else {
      const tmp = path + ".tmp-" + process.pid;
      symlinkSync(relative(local, join(plugins, name)), tmp);
      renameSync(tmp, path);
    }
  }
}
