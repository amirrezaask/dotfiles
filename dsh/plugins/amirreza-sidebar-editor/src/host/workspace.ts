/** Session workspace resolution, guarded file access, and Git worktree facts. */
import { execFile } from "node:child_process";
import { lstat, readFile, realpath, stat, writeFile } from "node:fs/promises";
import { basename, dirname, isAbsolute, join, relative, resolve } from "node:path";
import { promisify } from "node:util";

const run = promisify(execFile);

/** Largest file the editor opens or saves. */
export const MAX_FILE_BYTES = 8 * 1024 * 1024;

/** A failure the browser renders as a message rather than a crash. */
export class EditorError extends Error {
  readonly code: string;
  readonly status: number;

  constructor(code: string, message: string, status = 400) {
    super(message);
    this.name = "EditorError";
    this.code = code;
    this.status = status;
  }
}

/** The slice of the Host Session store this plugin reads. */
export interface SessionStore {
  get(id: string): { readonly header: { readonly cwd?: string } } | undefined;
}

/** The slice of the Host Context this plugin reads. */
export interface HostContext {
  readonly sessions: SessionStore;
}

/** Resolve the current thread's working directory, which is its worktree when one was entered. */
export async function sessionRoot(ctx: HostContext, sessionId: string): Promise<string> {
  const session = ctx.sessions.get(sessionId);
  const cwd = session?.header.cwd;
  if (cwd === undefined || cwd === "") {
    throw new EditorError("session/not-found", `Session "${sessionId}" has no working directory.`, 404);
  }
  try {
    return await realpath(cwd);
  } catch {
    throw new EditorError("workspace/not-found", `The working directory does not exist: ${cwd}`, 404);
  }
}

/** Whether a resolved path is the root or lies below it. */
export function isInside(root: string, candidate: string): boolean {
  const rel = relative(root, candidate);
  return rel === "" || (!rel.startsWith("..") && !isAbsolute(rel));
}

/**
 * Resolve a requested path against a Session root and refuse anything outside it.
 * A path that does not exist yet resolves through its parent, so a save cannot
 * escape through a missing final segment.
 */
export async function resolveTarget(root: string, requested: string): Promise<string> {
  if (typeof requested !== "string" || requested === "") {
    throw new EditorError("file/path-required", "A file path is required.");
  }
  const absolute = isAbsolute(requested) ? resolve(requested) : resolve(root, requested);
  const canonicalRoot = await realpath(root).catch(() => root);
  let canonical: string;
  try {
    canonical = await realpath(absolute);
  } catch {
    try {
      canonical = join(await realpath(dirname(absolute)), basename(absolute));
    } catch {
      throw new EditorError("file/not-found", `No such file or directory: ${requested}`, 404);
    }
  }
  if (!isInside(canonicalRoot, canonical)) {
    throw new EditorError("file/outside-workspace", `The path is outside this thread's worktree: ${requested}`, 403);
  }
  return canonical;
}

/** Read one UTF-8 text file inside the Session root. */
export async function readTextFile(root: string, requested: string): Promise<{
  readonly path: string;
  readonly content: string;
  readonly mtimeMs: number;
  readonly size: number;
}> {
  const path = await resolveTarget(root, requested);
  const info = await lstat(path);
  if (info.isSymbolicLink()) throw new EditorError("file/symlink", "The editor refuses symbolic links.", 400);
  if (!info.isFile()) throw new EditorError("file/not-regular", "The path is not a regular file.", 400);
  if (info.size > MAX_FILE_BYTES) {
    throw new EditorError("file/too-large", `The file is larger than ${MAX_FILE_BYTES} bytes.`, 413);
  }
  const bytes = await readFile(path);
  if (bytes.includes(0)) throw new EditorError("file/not-text", "The file is binary.", 415);
  let content: string;
  try {
    content = new TextDecoder("utf-8", { fatal: true }).decode(bytes);
  } catch {
    throw new EditorError("file/not-text", "The file is not valid UTF-8.", 415);
  }
  return { path, content, mtimeMs: info.mtimeMs, size: info.size };
}

/** Save one UTF-8 text file, refusing an overwrite of a file that changed after it was read. */
export async function writeTextFile(
  root: string,
  requested: string,
  content: string,
  expectedMtimeMs?: number,
): Promise<{ readonly path: string; readonly mtimeMs: number; readonly size: number }> {
  if (typeof content !== "string") throw new EditorError("file/content-required", "File content must be a string.");
  if (Buffer.byteLength(content, "utf8") > MAX_FILE_BYTES) {
    throw new EditorError("file/too-large", `The file is larger than ${MAX_FILE_BYTES} bytes.`, 413);
  }
  const path = await resolveTarget(root, requested);
  const current = await stat(path).catch(() => undefined);
  if (current !== undefined && !current.isFile()) {
    throw new EditorError("file/not-regular", "The path is not a regular file.", 400);
  }
  if (expectedMtimeMs !== undefined && current !== undefined && Math.abs(current.mtimeMs - expectedMtimeMs) > 1) {
    throw new EditorError("file/changed", "The file changed on disk since it was opened.", 409);
  }
  await writeFile(path, content, "utf8");
  const saved = await stat(path);
  return { path, mtimeMs: saved.mtimeMs, size: saved.size };
}

/** Stat one path inside the Session root. */
export async function statFile(root: string, requested: string): Promise<{
  readonly path: string;
  readonly exists: boolean;
  readonly mtimeMs?: number;
  readonly size?: number;
}> {
  const path = await resolveTarget(root, requested);
  const info = await stat(path).catch(() => undefined);
  return info === undefined
    ? { path, exists: false }
    : { path, exists: true, mtimeMs: info.mtimeMs, size: info.size };
}

/** The Git facts the sidebar shows beside the current thread's worktree. */
export interface WorktreeInfo {
  /** The Session's working directory, canonicalized. */
  readonly root: string;
  /** The repository top level, or null outside Git. */
  readonly repositoryRoot: string | null;
  /** The checked-out branch, or null for a detached HEAD or no repository. */
  readonly branch: string | null;
  /** Whether the working directory is a linked Git worktree rather than the main checkout. */
  readonly isWorktree: boolean;
}

/** Read the current thread's Git checkout, including a linked worktree's branch. */
export async function worktreeInfo(root: string): Promise<WorktreeInfo> {
  try {
    const { stdout } = await run(
      "git",
      ["-C", root, "rev-parse", "--show-toplevel", "--abbrev-ref", "HEAD", "--absolute-git-dir", "--git-common-dir"],
      { timeout: 5000, maxBuffer: 64 * 1024 },
    );
    const [repositoryRoot, branch, gitDir, commonDir] = stdout.trim().split("\n");
    if (repositoryRoot === undefined || gitDir === undefined || commonDir === undefined) {
      return { root, repositoryRoot: null, branch: null, isWorktree: false };
    }
    const absoluteGitDir = isAbsolute(gitDir) ? gitDir : resolve(repositoryRoot, gitDir);
    const absoluteCommonDir = isAbsolute(commonDir) ? commonDir : resolve(repositoryRoot, commonDir);
    return {
      root,
      repositoryRoot,
      branch: branch === undefined || branch === "HEAD" ? null : branch,
      isWorktree: absoluteGitDir !== absoluteCommonDir,
    };
  } catch {
    return { root, repositoryRoot: null, branch: null, isWorktree: false };
  }
}