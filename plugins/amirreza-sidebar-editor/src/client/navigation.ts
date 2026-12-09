/** Cross-file navigation shared by Monaco's opener and the tab bodies. */
import type * as Monaco from "monaco-editor";
import { fileAddress, parseFileAddress } from "./paths.ts";

/** A one-based editor position. */
export interface RevealPosition {
  readonly lineNumber: number;
  readonly column: number;
}

/** The actions an active editor tab can take for another file. */
export interface NavigationTarget {
  readonly sessionId: string;
  readonly openResource: (address: string, options?: {
    readonly paneId?: string;
    readonly replaceTab?: boolean;
    readonly preferNewPane?: boolean;
    readonly revealIfOpened?: boolean;
    readonly destination?: "sidebar" | "float";
  }) => void;
}

/** macOS and Windows compare paths case-insensitively; Linux does not. */
const CASE_INSENSITIVE = /mac|win/i.test(navigator.platform);

let target: NavigationTarget | undefined;
const editors = new Map<string, Monaco.editor.IStandaloneCodeEditor>();
const pending = new Map<string, RevealPosition>();

/** Address-independent key: tab addresses may re-encode the same file. */
function pathKey(sessionId: string, path: string): string {
  const normalized = path.replace(/\\/g, "/");
  return sessionId + "\u0000" + (CASE_INSENSITIVE ? normalized.toLowerCase() : normalized);
}

/** The key of one tab address, or the raw address for a foreign resource. */
function addressKey(address: string): string {
  const parsed = parseFileAddress(address);
  return parsed === undefined ? address : pathKey(parsed.sessionId, parsed.path);
}

/** Normalise Monaco's opener payload to a one-based position. */
export function positionOf(
  value: { readonly lineNumber: number; readonly column: number }
    | { readonly startLineNumber: number; readonly startColumn: number }
    | undefined,
): RevealPosition | undefined {
  if (value === undefined) return undefined;
  if ("startLineNumber" in value) return { lineNumber: value.startLineNumber, column: value.startColumn };
  return { lineNumber: value.lineNumber, column: value.column };
}

/** Make one editor tab the target for cross-file navigation. */
export function setNavigation(next: NavigationTarget): () => void {
  target = next;
  return () => { if (target === next) target = undefined; };
}

/** Track one live editor under its tab address. */
export function registerEditor(address: string, editor: Monaco.editor.IStandaloneCodeEditor): () => void {
  const key = addressKey(address);
  editors.set(key, editor);
  return () => { if (editors.get(key) === editor) editors.delete(key); };
}

/** Move one editor to a position and focus it. */
export function revealInEditor(editor: Monaco.editor.IStandaloneCodeEditor, position: RevealPosition): void {
  editor.setPosition({ lineNumber: position.lineNumber, column: position.column });
  editor.revealPositionInCenterIfOutsideViewport({ lineNumber: position.lineNumber, column: position.column });
  editor.focus();
}

/** Take a position a late-opening tab was asked to reveal. */
export function takePendingReveal(address: string): RevealPosition | undefined {
  const key = addressKey(address);
  const position = pending.get(key);
  if (position !== undefined) pending.delete(key);
  return position;
}

/**
 * Open or focus the file a language server points at.
 * @returns whether this editor claims the resource.
 */
export function openLocation(resource: Monaco.Uri, position: RevealPosition | undefined): boolean {
  const current = target;
  if (current === undefined || resource.scheme !== "file") return false;
  const key = pathKey(current.sessionId, resource.fsPath);
  const editor = editors.get(key);
  if (editor !== undefined) {
    if (position !== undefined) revealInEditor(editor, position);
    else editor.focus();
    return true;
  }
  if (position !== undefined) pending.set(key, position);
  current.openResource(fileAddress(current.sessionId, resource.fsPath), { revealIfOpened: true });
  return true;
}
