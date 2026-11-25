/** Browser half: the right-Sidebar file browser and Monaco editor. */
import type { ComponentType, ReactNode } from "react";
import type * as Monaco from "monaco-editor";
import { hostRequest, HostError } from "./client/api.ts";
import { activateSession, disposeLsp, ensureLsp } from "./client/lsp.ts";
import { setupMonaco, codeFontFamily, codeFontSize } from "./client/monaco.ts";
import {
  EDITOR_PATTERNS,
  displayName,
  fileAddress,
  isInside,
  languageFor,
  parseFileAddress,
  relativeTo,
} from "./client/paths.ts";
import { join } from "./client/posix.ts";
import { forgetStatus, setStatus, statusOf, subscribeStatus } from "./client/state.ts";

const id = "@local/amirreza-sidebar-editor";
const FILES_ID = id + "/files";
const EDITOR_ID = id + "/editor";
const FILES_KIND = "files";
const EDITOR_KIND = "editor";

type Selector<Value> = <Selected>(select: (value: Value) => Selected) => Selected;

interface Session {
  readonly id: string;
  readonly cwd?: string;
  readonly displayTitle: string;
}

interface SessionList {
  readonly phase: string;
  readonly byId: Readonly<Record<string, Session | undefined>>;
}

interface DirectoryEntry {
  readonly name: string;
  readonly type: "file" | "directory" | "other";
  readonly size?: number;
}

interface DirectoryListing {
  readonly entries: readonly DirectoryEntry[];
  readonly truncated: boolean;
}

type RemoteResult<T> =
  | { readonly ok: true; readonly value: T }
  | { readonly ok: false; readonly error: { readonly code: string; readonly message: string } };

interface WorkspaceFilesRemote {
  list(sessionId: string, path: string, signal: AbortSignal): Promise<RemoteResult<DirectoryListing>>;
}

interface TabActions {
  openResource(address: string, options?: {
    readonly paneId?: string;
    readonly replaceTab?: boolean;
    readonly preferNewPane?: boolean;
    readonly revealIfOpened?: boolean;
    readonly destination?: "sidebar" | "float";
  }): void;
  openTab(kind: string, options?: Record<string, unknown>): void;
  close(): void;
  bindCommands(commands: { readonly refresh?: () => void }): () => void;
}

interface TabInfo {
  readonly sidebar: { readonly expanded: boolean; readonly fullscreen: boolean };
  readonly panel: { readonly id: string; readonly isFloating: boolean };
  readonly tab: {
    readonly id: string;
    readonly kind: string;
    readonly contentId: string;
    readonly title: string;
    readonly visible: boolean;
    readonly signal: AbortSignal;
    readonly navigation: { readonly address: string; readonly revision: number };
    readonly actions: TabActions;
    readonly refreshShortcut?: { readonly aria?: string; readonly keys?: readonly string[] };
  };
}

type UseTabInfo = () => TabInfo;

interface ReadResult {
  readonly path: string;
  readonly content: string;
  readonly mtimeMs: number;
  readonly size: number;
}

interface WriteResult {
  readonly path: string;
  readonly mtimeMs: number;
  readonly size: number;
}

interface WorktreeInfo {
  readonly root: string;
  readonly repositoryRoot: string | null;
  readonly branch: string | null;
  readonly isWorktree: boolean;
  readonly sessionId: string;
}

interface ModelRecord {
  readonly model: Monaco.editor.ITextModel;
  savedContent: string;
  mtimeMs: number | undefined;
}

interface ClientContext {
  effect(setup: () => () => void, name: string): void;
  slots: {
    inject(slot: string, register: () => () => void): () => void;
    register<P>(options: {
      readonly name: string;
      readonly key: string;
    }, component: ComponentType<P>): () => void;
  };
  sidebarRightTabs: {
    register(definition: {
      readonly id: string;
      readonly kind: string;
      readonly priority?: "extension" | "builtin" | "fallback";
      readonly patterns?: readonly string[];
      readonly canOpen?: (address: string) => boolean;
      readonly title: (address: string) => string;
      readonly guide?: readonly {
        readonly id: string;
        readonly order: number;
        readonly commandId?: string;
        readonly title: () => string;
        readonly description?: () => string;
      }[];
    }): () => void;
  };
  sidebarRight: {
    registerCloseHandler(kind: string, handler: (sessionId: string, tab: { readonly contentId: string }) => void): () => void;
  };
  remote: {
    readonly workspaceFiles: WorkspaceFilesRemote;
  };
}

declare const window: Window & {
  __ModuleLoader__: {
    load(plugin: {
      id: string;
      factory(require: {
        (id: "react"): typeof import("react");
      }): {
        inject: string[];
        apply(ctx: ClientContext): void;
      };
    }): void;
  };
};

type FilesPageProps = {
  readonly sessionId: string;
  readonly useSessions: Selector<SessionList>;
  readonly useTabInfo: UseTabInfo;
};

type EditorPageProps = FilesPageProps;

interface LevelLoading {
  readonly status: "loading";
}

interface LevelReady {
  readonly status: "ready";
  readonly entries: readonly DirectoryEntry[];
  readonly truncated: boolean;
}

interface LevelError {
  readonly status: "error";
  readonly message: string;
}

type Level = LevelLoading | LevelReady | LevelError;

window.__ModuleLoader__.load({
  id,
  factory(require) {
    const React = require("react");
    const { useCallback, useEffect, useRef, useState, useSyncExternalStore } = React;

    const runtime: {
      remote: WorkspaceFilesRemote | undefined;
      monaco: typeof Monaco | undefined;
    } = { remote: undefined, monaco: undefined };

    const models = new Map<string, ModelRecord>();

    function monacoRuntime(): typeof Monaco {
      runtime.monaco ??= setupMonaco();
      return runtime.monaco;
    }

    const icons: Readonly<Record<string, string>> = {
      folder: "M2.5 5.5a1 1 0 0 1 1-1h3.2l1.5 1.5h5.8a1 1 0 0 1 1 1v7a1 1 0 0 1-1 1H3.5a1 1 0 0 1-1-1z",
      file: "M5 2.5h5l4 4v11H5z M10 2.5v4h4",
      chevron: "m7 4 4 4-4 4",
      refresh: "M15 8a7 7 0 1 1-2-4.9 M15 2v4h-4",
      save: "M3 3h10l3 3v10H3z M6 3v5h6V3 M6 16v-5h7v5",
      reload: "M5 8a3 3 0 0 1 5.2-2L12 8 M12 4v4H8 M15 8a3 3 0 0 1-5.2 2L8 8 M8 12v4h4",
      branch: "M5 5v6m6-5v1a4 4 0 0 1-4 4H5 M5 5a1.5 1.5 0 1 0 0-3 1.5 1.5 0 0 0 0 3zm0 11a1.5 1.5 0 1 0 0-3 1.5 1.5 0 0 0 0 3zm6-9a1.5 1.5 0 1 0 0-3 1.5 1.5 0 0 0 0 3z",
      worktree: "M3 4h14v12H3z M8 4v12 M11 8l3 2-3 2",
      eye: "M2 9s2.5-4 8-4 8 4 8 4-2.5 4-8 4-8-4-8-4z M9 9a2 2 0 1 0 0-4 2 2 0 0 0 0 4z",
      error: "M9 2 17 16H1z M9 7v4 M9 13v.5",
    };

    function Icon({ name, size = 14 }: { readonly name: keyof typeof icons | string; readonly size?: number }): ReactNode {
      return (
        <svg
          aria-hidden="true"
          width={size}
          height={size}
          viewBox="0 0 18 18"
          fill="none"
          stroke="currentColor"
          strokeWidth="1.4"
          strokeLinecap="round"
          strokeLinejoin="round"
        >
          <path d={icons[name] ?? icons.file} />
        </svg>
      );
    }

    function useWorktree(sessionId: string, root: string | undefined): WorktreeInfo | undefined {
      const [info, setInfo] = useState<WorktreeInfo | undefined>(undefined);
      useEffect(() => {
        if (root === undefined) {
          setInfo(undefined);
          return;
        }
        let cancelled = false;
        hostRequest<WorktreeInfo>({ op: "worktree", sessionId }).then((value) => {
          if (!cancelled) setInfo(value);
        }).catch(() => {
          if (!cancelled) setInfo(undefined);
        });
        return () => { cancelled = true; };
      }, [sessionId, root]);
      return info;
    }

    function useEditorStatus(address: string) {
      return useSyncExternalStore(subscribeStatus, () => statusOf(address));
    }

    function compareEntries(left: DirectoryEntry, right: DirectoryEntry): number {
      if (left.type === "directory" && right.type !== "directory") return -1;
      if (right.type === "directory" && left.type !== "directory") return 1;
      return left.name.localeCompare(right.name, undefined, { numeric: true, sensitivity: "base" });
    }

    function FilesTitle({ useTabInfo }: { readonly useTabInfo: UseTabInfo }): ReactNode {
      const { tab } = useTabInfo();
      return (
        <span className="ase-editor-title">
          <span className="ase-glyph"><Icon name="folder" /></span>
          <span className="ase-editor-title-name">{tab.title}</span>
        </span>
      );
    }

    function EditorTitle({ useTabInfo }: { readonly useTabInfo: UseTabInfo }): ReactNode {
      const { tab } = useTabInfo();
      const status = useEditorStatus(tab.contentId);
      const parsed = parseFileAddress(tab.contentId);
      return (
        <span className="ase-editor-title">
          <span className="ase-glyph"><Icon name="file" /></span>
          <span className="ase-editor-title-name">{parsed === undefined ? tab.title : displayName(parsed.path)}</span>
          {status.dirty ? <span className="ase-dirty" title="Unsaved changes" /> : null}
        </span>
      );
    }

    function FilesPage(props: FilesPageProps): ReactNode {
      const { tab, panel } = props.useTabInfo();
      const root = props.useSessions((sessions) => sessions.byId[props.sessionId]?.cwd);
      const worktree = useWorktree(props.sessionId, root);
      const [levels, setLevels] = useState<Record<string, Level>>({});
      const [expanded, setExpanded] = useState<Set<string>>(new Set());
      const [filter, setFilter] = useState("");
      const [showHidden, setShowHidden] = useState(false);
      const levelsRef = useRef<Record<string, Level>>({});
      const controllers = useRef(new Map<string, AbortController>());
      levelsRef.current = levels;

      const load = useCallback((path: string, force = false) => {
        if (runtime.remote === undefined) return;
        const current = levelsRef.current[path];
        if (!force && current !== undefined && current.status !== "error") return;
        controllers.current.get(path)?.abort();
        const controller = new AbortController();
        controllers.current.set(path, controller);
        setLevels((previous) => ({ ...previous, [path]: { status: "loading" } }));
        void runtime.remote.list(props.sessionId, path, controller.signal).then((result) => {
          if (controller.signal.aborted) return;
          if (result.ok) {
            setLevels((previous) => ({
              ...previous,
              [path]: { status: "ready", entries: result.value.entries, truncated: result.value.truncated },
            }));
          } else {
            setLevels((previous) => ({ ...previous, [path]: { status: "error", message: result.error.message } }));
          }
        }).catch((error: unknown) => {
          if (controller.signal.aborted) return;
          setLevels((previous) => ({
            ...previous,
            [path]: { status: "error", message: error instanceof Error ? error.message : String(error) },
          }));
        });
      }, [props.sessionId]);

      useEffect(() => {
        for (const controller of controllers.current.values()) controller.abort();
        controllers.current.clear();
        levelsRef.current = {};
        setLevels({});
        setFilter("");
        if (root !== undefined) {
          setExpanded(new Set([root]));
          load(root, true);
        } else {
          setExpanded(new Set());
        }
      }, [root, load]);

      const reload = useCallback(() => {
        if (root === undefined) return;
        for (const controller of controllers.current.values()) controller.abort();
        controllers.current.clear();
        const open = new Set(expanded);
        open.add(root);
        for (const path of open) load(path, true);
      }, [expanded, load, root]);

      useEffect(() => tab.actions.bindCommands({ refresh: reload }), [reload, tab.actions]);

      const toggle = useCallback((path: string) => {
        setExpanded((previous) => {
          const next = new Set(previous);
          if (next.has(path)) next.delete(path);
          else {
            next.add(path);
            if (levelsRef.current[path] === undefined) load(path);
          }
          return next;
        });
      }, [load]);

      const openFile = useCallback((path: string) => {
        const address = fileAddress(props.sessionId, path);
        if (panel.isFloating) tab.actions.openResource(address);
        else tab.actions.openResource(address, { paneId: panel.id });
      }, [panel.id, panel.isFloating, props.sessionId, tab.actions]);

      const visible = useCallback((entry: DirectoryEntry): boolean => {
        if (!showHidden && entry.name.startsWith(".")) return false;
        if (filter !== "" && !entry.name.toLowerCase().includes(filter.toLowerCase())) return false;
        return true;
      }, [filter, showHidden]);

      const renderLevel = (path: string, depth: number): ReactNode[] => {
        const level = levels[path];
        if (level === undefined) return [];
        if (level.status === "loading") {
          return [<div key={path + ":loading"} className="ase-message" style={{ paddingLeft: 12 + depth * 14 }}>Loading…</div>];
        }
        if (level.status === "error") {
          return [<div key={path + ":error"} className="ase-message" style={{ paddingLeft: 12 + depth * 14 }}>{level.message}</div>];
        }
        const entries = level.entries.filter(visible).sort(compareEntries);
        if (entries.length === 0) {
          return [<div key={path + ":empty"} className="ase-message" style={{ paddingLeft: 12 + depth * 14 }}>{level.entries.length === 0 ? "Empty directory" : "No matches"}</div>];
        }
        const rows: ReactNode[] = [];
        for (const entry of entries) {
          const child = join(path, entry.name);
          const directory = entry.type === "directory";
          const open = expanded.has(child);
          rows.push(
            <button
              key={child}
              type="button"
              className="ase-row"
              data-kind={directory ? "directory" : "file"}
              style={{ paddingLeft: 6 + depth * 14 }}
              title={child}
              onClick={() => { if (directory) toggle(child); else openFile(child); }}
            >
              <span className="ase-twisty" data-open={open ? "true" : "false"}>
                {directory ? <Icon name="chevron" size={12} /> : null}
              </span>
              <span className="ase-glyph"><Icon name={directory ? "folder" : "file"} /></span>
              <span className="ase-row-name">{entry.name}</span>
            </button>,
          );
          if (directory && open) rows.push(...renderLevel(child, depth + 1));
        }
        if (level.truncated) {
          rows.push(<div key={path + ":truncated"} className="ase-message" style={{ paddingLeft: 12 + depth * 14 }}>More entries are not shown.</div>);
        }
        return rows;
      };

      if (root === undefined) {
        return (
          <div className="ase-page">
              <div className="ase-message">This thread has no working directory yet.</div>
          </div>
        );
      }

      return (
        <div className="ase-page">
          <div className="ase-header">
            <div className="ase-header-row">
              <div className="ase-worktree">
                <span className="ase-worktree-name" title={root}>{displayName(root)}</span>
                {worktree?.branch ? <span className="ase-badge" data-tone="branch"><Icon name="branch" size={11} />{worktree.branch}</span> : null}
                {worktree?.isWorktree ? <span className="ase-badge" title={worktree.repositoryRoot ?? undefined}>worktree</span> : null}
              </div>
              <div className="ase-header-actions">
                <button
                  type="button"
                  className="ase-tool"
                  aria-label="Show hidden files"
                  aria-pressed={showHidden}
                  title={showHidden ? "Hide hidden files" : "Show hidden files"}
                  onClick={() => setShowHidden((value) => !value)}
                >
                  <Icon name="eye" />
                </button>
                <button type="button" className="ase-tool" aria-label="Refresh" title="Refresh" onClick={reload}>
                  <Icon name="refresh" />
                </button>
              </div>
            </div>
            <div className="ase-path" title={root}>{root}</div>
            <input
              className="ase-filter"
              aria-label="Filter files"
              placeholder="Filter files…"
              value={filter}
              onChange={(event) => setFilter(event.currentTarget.value)}
            />
          </div>
          <div className="ase-tree" role="tree" aria-label="Worktree files">
            {renderLevel(root, 0)}
          </div>
        </div>
      );
    }

    function EditorPage(props: EditorPageProps): ReactNode {
      const { tab } = props.useTabInfo();
      const address = tab.contentId;
      const parsed = parseFileAddress(address) ?? parseFileAddress(tab.navigation.address);
      const root = props.useSessions((sessions) => sessions.byId[props.sessionId]?.cwd);
      const worktree = useWorktree(props.sessionId, root);
      const [phase, setPhase] = useState<"loading" | "ready" | "error" | "outside">("loading");
      const [message, setMessage] = useState<string | undefined>(undefined);
      const [position, setPosition] = useState({ line: 1, column: 1 });
      const [server, setServer] = useState<string | undefined>(undefined);
      const containerRef = useRef<HTMLDivElement | null>(null);
      const editorRef = useRef<Monaco.editor.IStandaloneCodeEditor | null>(null);
      const modelRef = useRef<Monaco.editor.ITextModel | null>(null);
      const savedRef = useRef<{ content: string; mtimeMs: number | undefined }>({ content: "", mtimeMs: undefined });
      const status = useEditorStatus(address);

      const save = useCallback(async () => {
        const model = modelRef.current;
        if (model === null || parsed === undefined) return;
        const content = model.getValue();
        setStatus(address, { saving: true, error: undefined });
        try {
          const result = await hostRequest<WriteResult>({
            op: "write",
            sessionId: props.sessionId,
            path: parsed.path,
            content,
            expectedMtimeMs: savedRef.current.mtimeMs,
          });
          savedRef.current = { content, mtimeMs: result.mtimeMs };
          const record = models.get(address);
          if (record !== undefined) {
            record.savedContent = content;
            record.mtimeMs = result.mtimeMs;
          }
          setStatus(address, { dirty: false, saving: false, mtimeMs: result.mtimeMs, error: undefined });
        } catch (error) {
          setStatus(address, { saving: false, error: error instanceof Error ? error.message : String(error) });
        }
      }, [address, parsed?.path, props.sessionId]);

      const reload = useCallback(async () => {
        if (parsed === undefined) return;
        const model = modelRef.current;
        if (model !== null && model.getValue() !== savedRef.current.content
          && !window.confirm("Discard unsaved changes and reload this file?")) return;
        try {
          const file = await hostRequest<ReadResult>({ op: "read", sessionId: props.sessionId, path: parsed.path });
          savedRef.current = { content: file.content, mtimeMs: file.mtimeMs };
          model?.setValue(file.content);
          const record = models.get(address);
          if (record !== undefined) {
            record.savedContent = file.content;
            record.mtimeMs = file.mtimeMs;
          }
          setStatus(address, { dirty: false, error: undefined, mtimeMs: file.mtimeMs });
        } catch (error) {
          setStatus(address, { error: error instanceof Error ? error.message : String(error) });
        }
      }, [address, parsed?.path, props.sessionId]);

      useEffect(() => tab.actions.bindCommands({ refresh: () => { void reload(); } }), [reload, tab.actions]);

      useEffect(() => {
        let cancelled = false;
        const controller = new AbortController();
        setPhase("loading");
        setMessage(undefined);
        async function load(): Promise<void> {
          if (parsed === undefined) {
            setPhase("error");
            setMessage("This tab does not address a file.");
            return;
          }
          if (root === undefined) {
            setPhase("error");
            setMessage("This thread has no working directory.");
            return;
          }
          if (!isInside(root, parsed.path)) {
            setPhase("outside");
            setMessage("This file is outside the thread's current worktree. Open it again from the file browser.");
            return;
          }
          activateSession(props.sessionId, root);
          const language = languageFor(parsed.path);
          setServer(language.server);
          if (language.server !== undefined) ensureLsp(language.server);
          try {
            const file = await hostRequest<ReadResult>({ op: "read", sessionId: props.sessionId, path: parsed.path }, controller.signal);
            if (cancelled) return;
            const monaco = monacoRuntime();
            const uri = monaco.Uri.file(file.path);
            let model = monaco.editor.getModel(uri);
            if (model === null) {
              model = monaco.editor.createModel(file.content, language.id, uri);
              savedRef.current = { content: file.content, mtimeMs: file.mtimeMs };
            } else {
              const record = models.get(address);
              if (record === undefined || record.savedContent === model.getValue()) {
                model.setValue(file.content);
                savedRef.current = { content: file.content, mtimeMs: file.mtimeMs };
              } else {
                savedRef.current = { content: record.savedContent, mtimeMs: record.mtimeMs };
              }
            }
            models.set(address, {
              model,
              savedContent: savedRef.current.content,
              mtimeMs: savedRef.current.mtimeMs,
            });
            modelRef.current = model;
            setStatus(address, {
              dirty: model.getValue() !== savedRef.current.content,
              mtimeMs: savedRef.current.mtimeMs,
              error: undefined,
            });
            setPhase("ready");
          } catch (error) {
            if (cancelled) return;
            setPhase("error");
            setMessage(error instanceof Error ? error.message : String(error));
          }
        }
        void load();
        return () => { cancelled = true; controller.abort(); };
      }, [address, parsed?.path, props.sessionId, root]);

      useEffect(() => {
        if (phase !== "ready" || containerRef.current === null || modelRef.current === null) return;
        const monaco = monacoRuntime();
        const editor = monaco.editor.create(containerRef.current, {
          model: modelRef.current,
          automaticLayout: true,
          theme: "dsh-sidebar-editor",
          fontSize: codeFontSize(),
          fontFamily: codeFontFamily(),
          minimap: { enabled: false },
          scrollBeyondLastLine: false,
          wordWrap: "off",
          lineNumbers: "on",
          renderWhitespace: "selection",
          tabSize: 2,
          padding: { top: 8, bottom: 8 },
          smoothScrolling: true,
          cursorBlinking: "smooth",
          cursorSmoothCaretAnimation: "on",
          bracketPairColorization: { enabled: true },
          guides: { bracketPairs: true, indentation: true },
          scrollbar: { verticalScrollbarSize: 8, horizontalScrollbarSize: 8 },
        });
        editorRef.current = editor;
        editor.onDidChangeCursorPosition((event) => {
          setPosition({ line: event.position.lineNumber, column: event.position.column });
        });
        const change = editor.onDidChangeModelContent(() => {
          const model = modelRef.current;
          if (model === null) return;
          setStatus(address, { dirty: model.getValue() !== savedRef.current.content, mtimeMs: savedRef.current.mtimeMs });
        });
        editor.addCommand(monaco.KeyMod.CtrlCmd | monaco.KeyCode.KeyS, () => { void save(); });
        return () => {
          change.dispose();
          editor.dispose();
          editorRef.current = null;
          const model = modelRef.current;
          if (model === null) return;
          const record = models.get(address);
          if (record !== undefined && record.savedContent === model.getValue()) {
            model.dispose();
            models.delete(address);
            forgetStatus(address);
          }
        };
      }, [address, phase, save]);

      const language = parsed === undefined ? undefined : languageFor(parsed.path);
      const relative = parsed === undefined || root === undefined ? "" : relativeTo(root, parsed.path);

      return (
        <div className="ase-editor">
          <div className="ase-header">
            <div className="ase-header-row">
              <span className="ase-worktree-name" title={parsed?.path}>{parsed === undefined ? tab.title : displayName(parsed.path)}</span>
              {status.dirty ? <span className="ase-badge" data-tone="branch">unsaved</span> : null}
              <div className="ase-header-actions">
                <button
                  type="button"
                  className="ase-tool"
                  aria-label="Save"
                  title="Save (⌘S)"
                  disabled={!status.dirty || status.saving}
                  onClick={() => { void save(); }}
                >
                  <Icon name="save" />
                </button>
                <button type="button" className="ase-tool" aria-label="Reload" title="Reload from disk" onClick={() => { void reload(); }}>
                  <Icon name="reload" />
                </button>
              </div>
            </div>
            <div className="ase-header-row">
              <span className="ase-path" title={parsed?.path}>{relative}</span>
              {worktree?.branch ? <span className="ase-badge" data-tone="branch"><Icon name="branch" size={11} />{worktree.branch}</span> : null}
              {worktree?.isWorktree ? <span className="ase-badge">worktree</span> : null}
            </div>
          </div>
          {status.error !== undefined ? <div className="ase-error">{status.error}</div> : null}
          {phase === "error" || phase === "outside" ? (
            <div className="ase-message">{message}</div>
          ) : (
            <div className="ase-editor-body" ref={containerRef} data-editor-body />
          )}
          <div className="ase-status">
            {phase === "ready" ? <span>Ln {position.line}, Col {position.column}</span> : <span>{phase === "loading" ? "Loading…" : "Unavailable"}</span>}
            {language !== undefined ? <span>{language.id}</span> : null}
            {server !== undefined ? <span title="TypeScript language server">LSP</span> : null}
            {status.saving ? <span className="ase-saving">Saving…</span> : null}
            <span className="ase-status-spacer" />
            {worktree?.root ? <span title={worktree.root}>{displayName(worktree.root)}</span> : null}
          </div>
        </div>
      );
    }

    const filesDefinition = {
      id: FILES_ID,
      kind: FILES_KIND,
      priority: "extension" as const,
      title: () => "Editor",
      guide: [{
        id: "editor",
        order: 10,
        commandId: "workspace.files",
        title: () => "Editor",
        description: () => "Browse the worktree and edit files with Monaco and LSP",
      }],
    };

    const editorDefinition = {
      id: EDITOR_ID,
      kind: EDITOR_KIND,
      priority: "extension" as const,
      patterns: EDITOR_PATTERNS,
      title: (address: string): string => {
        const parsed = parseFileAddress(address);
        return parsed === undefined ? "Editor" : displayName(parsed.path);
      },
    };

    return {
      inject: ["slots", "sidebarRightTabs", "sidebarRight", "sessions", "remote", "remote.workspaceFiles"],
      apply(ctx: ClientContext): void {
        runtime.remote = ctx.remote.workspaceFiles;
        monacoRuntime();
        ctx.effect(() => ctx.sidebarRightTabs.register(filesDefinition), "amirreza-sidebar-editor: files type");
        ctx.effect(() => ctx.sidebarRightTabs.register(editorDefinition), "amirreza-sidebar-editor: editor type");
        ctx.effect(() => ctx.slots.inject("sidebar.right.pane.tab", () => ctx.slots.register({
          name: "sidebar.right.pane.tab",
          key: FILES_ID,
        }, FilesPage as ComponentType<unknown>)), "amirreza-sidebar-editor: files body");
        ctx.effect(() => ctx.slots.inject("sidebar.right.pane.tab", () => ctx.slots.register({
          name: "sidebar.right.pane.tab",
          key: EDITOR_ID,
        }, EditorPage as ComponentType<unknown>)), "amirreza-sidebar-editor: editor body");
        ctx.effect(() => ctx.slots.inject("sidebar.right.pane.tab.title", () => ctx.slots.register({
          name: "sidebar.right.pane.tab.title",
          key: FILES_ID,
        }, FilesTitle as ComponentType<unknown>)), "amirreza-sidebar-editor: files title");
        ctx.effect(() => ctx.slots.inject("sidebar.right.pane.tab.title", () => ctx.slots.register({
          name: "sidebar.right.pane.tab.title",
          key: EDITOR_ID,
        }, EditorTitle as ComponentType<unknown>)), "amirreza-sidebar-editor: editor title");
        ctx.effect(() => ctx.sidebarRight.registerCloseHandler(EDITOR_KIND, (_sessionId, tab) => {
          const record = models.get(tab.contentId);
          if (record === undefined) return;
          if (statusOf(tab.contentId).dirty && !window.confirm("Discard unsaved changes to " + displayName(record.model.uri.path) + "?")) {
            throw new Error("Unsaved changes");
          }
          record.model.dispose();
          models.delete(tab.contentId);
          forgetStatus(tab.contentId);
        }), "amirreza-sidebar-editor: close handler");
        ctx.effect(() => () => {
          for (const record of models.values()) record.model.dispose();
          models.clear();
          disposeLsp();
        }, "amirreza-sidebar-editor: cleanup");
      },
    };
  },
});