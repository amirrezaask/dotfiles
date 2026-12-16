/** Browser-side path, address, and language helpers. */
import { basename, extname, isAbsolute, relative } from "./posix.ts";

/** A Monaco language id and the language server family that serves it. */
export interface Language {
  readonly id: string;
  readonly server?: string;
}

const LANGUAGES: Readonly<Record<string, Language>> = {
  ".ts": { id: "typescript", server: "typescript" },
  ".mts": { id: "typescript", server: "typescript" },
  ".cts": { id: "typescript", server: "typescript" },
  ".tsx": { id: "typescript", server: "typescript" },
  ".js": { id: "javascript", server: "typescript" },
  ".mjs": { id: "javascript", server: "typescript" },
  ".cjs": { id: "javascript", server: "typescript" },
  ".jsx": { id: "javascript", server: "typescript" },
  ".json": { id: "json", server: "json" },
  ".jsonc": { id: "json", server: "json" },
  ".css": { id: "css", server: "css" },
  ".scss": { id: "scss", server: "css" },
  ".less": { id: "less", server: "css" },
  ".html": { id: "html", server: "html" },
  ".htm": { id: "html", server: "html" },
  ".md": { id: "markdown" },
  ".mdx": { id: "mdx" },
  ".py": { id: "python" },
  ".rs": { id: "rust" },
  ".go": { id: "go" },
  ".java": { id: "java" },
  ".c": { id: "c" },
  ".h": { id: "c" },
  ".cc": { id: "cpp" },
  ".cpp": { id: "cpp" },
  ".cxx": { id: "cpp" },
  ".hpp": { id: "cpp" },
  ".cs": { id: "csharp" },
  ".rb": { id: "ruby" },
  ".php": { id: "php" },
  ".sh": { id: "shell" },
  ".bash": { id: "shell" },
  ".zsh": { id: "shell" },
  ".yml": { id: "yaml" },
  ".yaml": { id: "yaml" },
  ".toml": { id: "ini" },
  ".ini": { id: "ini" },
  ".xml": { id: "xml" },
  ".sql": { id: "sql" },
  ".graphql": { id: "graphql" },
  ".gql": { id: "graphql" },
  ".vue": { id: "html" },
  ".svelte": { id: "html" },
  ".txt": { id: "plaintext" },
  ".env": { id: "ini" },
};

/** The Monaco language for a file path. */
export function languageFor(path: string): Language {
  const name = basename(path).toLowerCase();
  if (name === "dockerfile" || name.startsWith("dockerfile.")) return { id: "dockerfile" };
  if (name === "makefile" || name === "gnumakefile") return { id: "plaintext" };
  return LANGUAGES[extname(name)] ?? { id: "plaintext" };
}

/** The display name of one language server family. */
export function serverLabel(server: string): string {
  switch (server) {
    case "typescript": return "TypeScript";
    case "javascript": return "JavaScript";
    case "css": return "CSS";
    case "json": return "JSON";
    case "html": return "HTML";
    default: return server;
  }
}

/** The file extensions the editor claims in the right Sidebar. */
export const EDITOR_PATTERNS: readonly string[] = [
  ...Object.keys(LANGUAGES).map((extension) => "*" + extension),
  "Dockerfile",
  "Dockerfile.*",
  "Makefile",
];

/** Encode one address segment while keeping drive letters readable. */
function encodeSegment(value: string): string {
  return encodeURIComponent(value).replace(/%3A/gi, ":");
}

/** The `dsh-resource://file/session/<id>/<path>` address of a file. */
export function fileAddress(sessionId: string, absolutePath: string): string {
  const normalized = absolutePath.replace(/\\/g, "/");
  const encoded = normalized.split("/").map(encodeSegment).join("/");
  return "dsh-resource://file/session/" + encodeSegment(sessionId) + "/" + encoded;
}

/** The parts of a session file address. */
export interface ParsedAddress {
  readonly sessionId: string;
  readonly path: string;
}

/** Read a session file address, or undefined for any other address. */
export function parseFileAddress(address: string): ParsedAddress | undefined {
  const prefix = "dsh-resource://file/session/";
  if (!address.startsWith(prefix)) return undefined;
  const end = address.search(/[?#]/);
  const rest = address.slice(prefix.length, end === -1 ? undefined : end).split("/");
  const [sessionId, ...segments] = rest;
  if (sessionId === undefined || sessionId === "" || segments.length === 0) return undefined;
  try {
    return { sessionId: decodeURIComponent(sessionId), path: segments.map(decodeURIComponent).join("/") };
  } catch {
    return undefined;
  }
}

/** Whether a path is the root or lies below it. */
export function isInside(root: string, candidate: string): boolean {
  const rel = relative(root, candidate);
  return rel === "" || (!rel.startsWith("..") && !isAbsolute(rel));
}

/** A path relative to the root, with no leading slash. */
export function relativeTo(root: string, path: string): string {
  return relative(root, path).replace(/^\\/g, "").replace(/\\/g, "/");
}

/** The display name of a path. */
export function displayName(path: string): string {
  return basename(path) || path;
}

