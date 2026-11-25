/** Tiny POSIX path helpers; file addresses always use "/". */

/** Join a parent and child with one slash. */
export function join(parent: string, child: string): string {
  return parent.replace(/[/\\]+$/, "") + "/" + child;
}

/** The last path segment. */
export function basename(path: string): string {
  const clean = path.replace(/[/\\]+$/, "");
  return clean.slice(clean.lastIndexOf("/") + 1);
}

/** The last dot segment, lowercased; empty when the name has no dot. */
export function extname(path: string): string {
  const name = basename(path);
  const index = name.lastIndexOf(".");
  return index <= 0 ? "" : name.slice(index).toLowerCase();
}

/** Whether a path begins with a separator. */
export function isAbsolute(path: string): boolean {
  return path.startsWith("/") || /^[A-Za-z]:[\\/]/.test(path);
}

/** The path relative to a root, using "/" separators. */
export function relative(root: string, path: string): string {
  const normalizedRoot = root.replace(/[/\\]+$/, "");
  if (path === normalizedRoot) return "";
  if (path.startsWith(normalizedRoot + "/") || path.startsWith(normalizedRoot + "\\")) {
    return path.slice(normalizedRoot.length + 1).replace(/\\/g, "/");
  }
  return path.replace(/\\/g, "/");
}