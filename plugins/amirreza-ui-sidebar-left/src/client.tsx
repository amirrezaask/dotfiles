/**
 * Browser half: the Threads sidebar. Owns presentation only - every action
 * goes through the uiWorkspace service, so pin, archive and ordering keep
 * their host-side rules.
 */
import type { ComponentProps, ComponentType, HTMLAttributes, ReactNode } from "react";
import {
  attentionOf,
  buildView,
  countThreads,
  groupState,
  recordedBranch,
  threadAge,
  windowGroup,
  type Session,
  type SessionList,
  type SessionStatus,
  type WorkspaceList,
} from "./threads.ts";
import css from "./sidebar.css";

type Selector<Value> = <Selected>(select: (value: Value) => Selected) => Selected;

const ENTRY_ID = "amirreza-ui-sidebar-left";
const COLLAPSED_KEY = "amirreza-sidebar.collapsed";

const viewMenu = { kind: "amirreza-ui-sidebar-left.view", value: {} } as const;

const views = [
  { id: "workspace", label: "Group by workspace" },
  { id: "recent", label: "Recently updated" },
] as const;

type View = (typeof views)[number]["id"];

type MenuTrigger = Pick<HTMLAttributes<HTMLElement>, "onContextMenu" | "onKeyDown" | "tabIndex">;

type SessionTarget = { kind: "session"; value: { sessionId: string; displayTitle: string } };
type MenuTarget = typeof viewMenu | SessionTarget;

type ThreadsSettings = { view?: string; showArchived?: boolean };
type ConfigFormSnapshot<T> = { status: "loading" | "ready" | "unavailable"; value: T | undefined };
type ConfigForm<T> = {
  getSnapshot(): ConfigFormSnapshot<T>;
  subscribe(listener: () => void): () => void;
  set(field: string, value: unknown): Promise<boolean>;
};

type SidebarProps = {
  wide: boolean;
  useContextMenu(): { getTriggerProps(target: MenuTarget): MenuTrigger };
  useRemoteAccess(action: "session/create"): boolean;
  useSessionAccess(
    sessionId: string,
    action:
      | "workspace/archiveSession"
      | "workspace/unarchiveSession"
      | "workspace/pinSession"
      | "workspace/unpinSession",
  ): boolean;
  useWorkspaceAccess(workspaceId: string, action: "session/create"): boolean;
  useSessions: Selector<SessionList>;
  useSessionStatus: Selector<ReadonlyMap<string, SessionStatus>>;
  useWorkspaces: Selector<WorkspaceList>;
  usePanelInfo: Selector<{ activePanelId: string | null }>;
};

type SettingsLauncherProps = {
  t(key: "trigger"): string;
  openSettings(): void;
  settingsOpen: boolean;
  settingsShortcut?: { aria?: string };
};

type Dispose = () => void;

type UiWorkspaceActions = {
  openSession(id: string): void;
  startSession(workspaceId?: string): void;
  pinSession(id: string): Promise<void>;
  unpinSession(id: string): Promise<void>;
  archiveSession(id: string, options?: { stopActivity?: boolean }): Promise<void>;
  unarchiveSession(id: string): Promise<void>;
};

type ClientContext = {
  effect(setup: () => Dispose, name: string): void;
  inject(deps: string[], callback: (scope: { configForms: { get<T>(entryId: string): ConfigForm<T> } }) => void): void;
  contextMenus: {
    resolve(target: SessionTarget): {
      source: { getSnapshot(): readonly { id: string; commandId?: string }[] };
      ready: Promise<void>;
      select(id: string): void;
      dispose(): void;
    };
    register(contribution: {
      id: string;
      target: typeof viewMenu.kind;
      order: number;
      resolve(): { id: string; label: string; disabled: boolean; run(): void }[];
    }): Dispose;
  };
  coreUi: {
    Dialog: ComponentType<
      ComponentProps<"dialog"> & {
        initialFocusRef?: { current: HTMLInputElement | null };
        onDismiss(): void;
      }
    >;
  };
  slots: {
    inject(slot: string, register: () => Dispose): Dispose;
    register<P>(
      options: { name: string; id: string; priority?: number; locale?: string },
      component: ComponentType<P>,
    ): Dispose;
  };
  layout: { toggleSidebar(): void };
  uiWorkspace: UiWorkspaceActions;
};

declare const window: Window & {
  __ModuleLoader__: {
    load(plugin: {
      id: string;
      factory(require: {
        (id: "react"): typeof import("react");
        (id: "react-dom"): { createPortal(children: ReactNode, container: Element): ReactNode };
      }): { inject: string[]; apply(ctx: ClientContext): void };
    }): void;
  };
};

const ICONS = {
  search: "M7 12.5a5.5 5.5 0 1 0 0-11 5.5 5.5 0 0 0 0 11zM10.8 10.8 14 14",
  plus: "M8 3.5v9M3.5 8h9",
  chevron: "m5.5 6.5 2.5 2.5 2.5-2.5",
  pin: "M6 2.5h4l-.6 3.4 2.1 2.1H4.5l2.1-2.1zM8 8v5.5",
  archive: "M2.5 3h11v2.5h-11zM3.5 5.5v7h9v-7M6 8.5h4",
  branch:
    "M4.5 4.5v5m5-3.5v1a3 3 0 0 1-3 3h-2M4.5 4.5a1.5 1.5 0 1 0 0-3 1.5 1.5 0 0 0 0 3zm0 8a1.5 1.5 0 1 0 0-3 1.5 1.5 0 0 0 0 3zm5-8a1.5 1.5 0 1 0 0-3 1.5 1.5 0 0 0 0 3z",
  panel: "M2.5 3.5h11v9h-11zM6.5 3.5v9",
  settings:
    "M2.5 5.5h5M10.5 5.5h3M2.5 10.5h3M8.5 10.5h5M9 4a1.5 1.5 0 1 0 0 3 1.5 1.5 0 0 0 0-3M7 9a1.5 1.5 0 1 0 0 3 1.5 1.5 0 0 0 0-3",
  inbox: "M2.5 8.5h3l1 1.5h3l1-1.5h3M3.2 8.5 5 3.5h6l1.8 5v4h-9.6z",
  close: "m4.5 4.5 7 7M11.5 4.5l-7 7",
} as const;

function readCollapsed(): ReadonlySet<string> {
  try {
    const raw = window.localStorage.getItem(COLLAPSED_KEY);
    const parsed: unknown = raw === null ? [] : JSON.parse(raw);
    return new Set(
      Array.isArray(parsed) ? parsed.filter((value): value is string => typeof value === "string") : [],
    );
  } catch {
    return new Set();
  }
}

function writeCollapsed(collapsed: ReadonlySet<string>) {
  try {
    window.localStorage.setItem(COLLAPSED_KEY, JSON.stringify([...collapsed]));
  } catch {
    // Storage is a nicety; a failed write must not break the sidebar.
  }
}

window.__ModuleLoader__.load({
  id: "@local/amirreza-ui-sidebar-left",
  factory(require) {
    const React = require("react");
    const { createPortal } = require("react-dom");

function Icon({ name, size = 16, className }: { name: keyof typeof ICONS; size?: number; className?: string }) {
  return (
    <svg
      aria-hidden="true"
      width={size}
      height={size}
      viewBox="0 0 16 16"
      fill="none"
      stroke="currentColor"
      strokeWidth="1.4"
      strokeLinecap="round"
      strokeLinejoin="round"
      className={className}
    >
      <path d={ICONS[name]} />
    </svg>
  );
}

    let footer: HTMLSpanElement | null = null;
    const footerListeners = new Set<() => void>();
    const getFooter = () => footer;
    function subscribeFooter(listener: () => void) {
      footerListeners.add(listener);
      return () => {
        footerListeners.delete(listener);
      };
    }
    function setFooter(target: HTMLSpanElement | null) {
      footer = target;
      for (const listener of footerListeners) listener();
    }

    function SettingsLauncher({ t, openSettings, settingsOpen, settingsShortcut }: SettingsLauncherProps) {
      const target = React.useSyncExternalStore(subscribeFooter, getFooter);
      const label = t("trigger");
      if (!target) return null;
      return createPortal(
        <button
          type="button"
          className="dsh-threads-tool"
          aria-label={label}
          title={label}
          aria-haspopup="dialog"
          aria-expanded={settingsOpen}
          aria-keyshortcuts={settingsShortcut?.aria}
          onClick={() => openSettings()}
        >
          <Icon name="settings" />
        </button>,
        target,
      );
    }

    return {
      inject: ["slots", "layout", "uiWorkspace", "coreUi", "contextMenus"],
      apply(ctx) {
        const { Dialog } = ctx.coreUi;
        let view: View = "workspace";
        let showArchived = false;
        let adjusted = false;
        let form: ConfigForm<ThreadsSettings> | undefined;
        const listeners = new Set<() => void>();
        const isView = (value: unknown): value is View => views.some(({ id }) => id === value);

        ctx.inject(["configForms"], (scope) => {
          form = scope.configForms.get<ThreadsSettings>(ENTRY_ID);

          const adopt = () => {
            if (adjusted) return;
            const snapshot = form?.getSnapshot();
            if (snapshot?.status !== "ready" || snapshot.value === undefined) return;
            let changed = false;
            if (isView(snapshot.value.view) && snapshot.value.view !== view) {
              view = snapshot.value.view;
              changed = true;
            }
            if (
              typeof snapshot.value.showArchived === "boolean" &&
              snapshot.value.showArchived !== showArchived
            ) {
              showArchived = snapshot.value.showArchived;
              changed = true;
            }
            if (changed) for (const listener of listeners) listener();
          };

          ctx.effect(() => {
            adopt();
            const unsubscribe = form?.subscribe(adopt);
            return () => unsubscribe?.();
          }, "Threads: saved view");
        });

        ctx.effect(
          () =>
            ctx.contextMenus.register({
              id: viewMenu.kind,
              target: viewMenu.kind,
              order: 0,
              resolve: () => [
                ...views.map(({ id, label }) => ({
                  id,
                  label: view === id ? label + " (current)" : label,
                  disabled: view === id,
                  run() {
                    view = id;
                    adjusted = true;
                    for (const listener of listeners) listener();
                    void form?.set("view", id).catch(() => undefined);
                  },
                })),
                {
                  id: "archived",
                  label: showArchived ? "Hide archived" : "Show archived",
                  disabled: false,
                  run() {
                    showArchived = !showArchived;
                    adjusted = true;
                    for (const listener of listeners) listener();
                    void form?.set("showArchived", showArchived).catch(() => undefined);
                  },
                },
              ],
            }),
          "Threads: view options",
        );

        type RowProps = {
          session: Session;
          project: string;
          isActive: boolean;
          pinned: boolean;
          archived: boolean;
          status: SessionStatus | undefined;
          now: number;
          useSessionAccess: SidebarProps["useSessionAccess"];
          getTriggerProps(target: MenuTarget): MenuTrigger;
          onTogglePin(session: Session, pinned: boolean): void;
          onArchive(session: Session, archived: boolean): void;
          onOpen(session: Session): void;
        };

        function ThreadRow(props: RowProps) {
          const { session, project, isActive, pinned, archived, status, now } = props;
          const canPin = !archived &&
            props.useSessionAccess(session.id, pinned ? "workspace/unpinSession" : "workspace/pinSession");
          const canArchive = props.useSessionAccess(
            session.id,
            archived ? "workspace/unarchiveSession" : "workspace/archiveSession",
          );
          const attention = attentionOf(session, status);
          const branch = recordedBranch(session);
          const folder = session.cwd?.split(/[/\\]/u).filter(Boolean).at(-1);
          const meta: ReactNode[] = [<span className="dsh-threads-project" key="p">{project}</span>];
          if (branch) {
            meta.push(<span className="dsh-threads-dot" key="d1" aria-hidden="true">·</span>);
            meta.push(
              <span className="dsh-threads-branch" key="b" title={branch}>
                <Icon name="branch" size={11} />
                {branch}
              </span>,
            );
          } else if (folder && folder !== project) {
            meta.push(<span className="dsh-threads-dot" key="d2" aria-hidden="true">·</span>);
            meta.push(<span key="f" title={session.cwd}>{folder}</span>);
          }
          meta.push(<span className="dsh-threads-dot" key="d3" aria-hidden="true">·</span>);
          meta.push(
            <time key="t" dateTime={new Date(session.updatedAt).toISOString()}>
              {threadAge(session.updatedAt, now)}
            </time>,
          );

          const target: SessionTarget = {
            kind: "session",
            value: { sessionId: session.id, displayTitle: session.displayTitle || "New thread" },
          };
          const trigger = props.getTriggerProps(target);
          const title = session.displayTitle || "New thread";

          return (
            <li
              className="dsh-threads-row"
              data-thread-row
              data-id={session.id}
              data-state={attention?.tone ?? "idle"}
              data-active={isActive ? "true" : "false"}
            >
              <button
                type="button"
                className="dsh-threads-row-main"
                aria-current={isActive ? "page" : undefined}
                {...trigger}
                onClick={() => props.onOpen(session)}
                title={title}
              >
                <span className="dsh-threads-rail" aria-hidden="true" />
                <span className="dsh-threads-row-text">
                  <span className="dsh-threads-row-title">{title}</span>
                  <span className="dsh-threads-row-meta">{meta}</span>
                </span>
                <span className="dsh-threads-row-tail">
                  {attention ? (
                    <span className="dsh-threads-chip" data-tone={attention.tone}>
                      {attention.label}
                    </span>
                  ) : (
                    pinned && <Icon name="pin" size={12} className="dsh-threads-pinned" />
                  )}
                </span>
              </button>
              <span className="dsh-threads-row-actions">
                {canPin && (
                  <button
                    type="button"
                    className="dsh-threads-tool"
                    aria-label={(pinned ? "Unpin " : "Pin ") + title}
                    title={pinned ? "Unpin" : "Pin"}
                    onClick={() => props.onTogglePin(session, pinned)}
                  >
                    <Icon name="pin" size={13} />
                  </button>
                )}
                {canArchive && (
                  <button
                    type="button"
                    className="dsh-threads-tool"
                    aria-label={(archived ? "Unarchive " : "Archive ") + title}
                    title={archived ? "Unarchive" : "Archive"}
                    onClick={() => props.onArchive(session, archived)}
                  >
                    <Icon name="archive" size={13} />
                  </button>
                )}
              </span>
            </li>
          );
        }

        function QuickSwitcher({
          open,
          sessions,
          statuses,
          pinned,
          onClose,
          onOpen,
        }: {
          open: boolean;
          sessions: Session[];
          statuses: ReadonlyMap<string, SessionStatus>;
          pinned: readonly string[];
          onClose(): void;
          onOpen(session: Session): void;
        }) {
          const inputRef = React.useRef<HTMLInputElement | null>(null);
          const [text, setText] = React.useState("");
          const [cursor, setCursor] = React.useState(0);
          void statuses;
          void pinned;
          const terms = text.trim().toLowerCase().split(/\s+/u).filter(Boolean);
          const results = React.useMemo(
            () =>
              sessions.filter((session) => {
                const hay = (session.displayTitle + " " + (session.cwd ?? "") + " " + (recordedBranch(session) ?? "")).toLowerCase();
                return terms.every((term) => hay.includes(term));
              }),
            [sessions, text],
          );
          React.useEffect(() => {
            setCursor(0);
          }, [text]);
          if (!open) return null;
          const commit = (session: Session | undefined) => {
            if (session === undefined) return;
            onOpen(session);
            onClose();
          };
          return (
            <Dialog
              className="dsh-threads-palette"
              onDismiss={onClose}
              initialFocusRef={inputRef}
              aria-label="Switch to thread"
            >
              <div className="dsh-threads-palette-field">
                <Icon name="search" />
                <input
                  ref={inputRef}
                  value={text}
                  onChange={(event) => setText(event.currentTarget.value)}
                  placeholder="Switch to thread"
                  aria-label="Switch to thread"
                  onKeyDown={(event) => {
                    if (event.key === "ArrowDown") {
                      event.preventDefault();
                      setCursor((value) => Math.min(value + 1, results.length - 1));
                    } else if (event.key === "ArrowUp") {
                      event.preventDefault();
                      setCursor((value) => Math.max(value - 1, 0));
                    } else if (event.key === "Enter") {
                      event.preventDefault();
                      commit(results[cursor]);
                    }
                  }}
                />
                <button type="button" className="dsh-threads-tool" aria-label="Close" onClick={onClose}>
                  <Icon name="close" size={14} />
                </button>
              </div>
              {results.length === 0 ? (
                <p className="dsh-threads-palette-empty">No thread matches this filter.</p>
              ) : (
                <ul className="dsh-threads-palette-list">
                  {results.map((session, index) => (
                    <li key={session.id}>
                      <button
                        type="button"
                        className="dsh-threads-palette-row"
                        data-current={index === cursor ? "true" : "false"}
                        onMouseEnter={() => setCursor(index)}
                        onClick={() => commit(session)}
                      >
                        <span className="dsh-threads-palette-title">{session.displayTitle || "New thread"}</span>
                        <span className="dsh-threads-palette-hint">
                          {recordedBranch(session) ?? session.cwd?.split(/[/\\]/u).filter(Boolean).at(-1)}
                        </span>
                      </button>
                    </li>
                  ))}
                </ul>
              )}
            </Dialog>
          );
        }

        function Threads(props: SidebarProps) {
          const { wide, useContextMenu, useSessionAccess, useWorkspaceAccess, useRemoteAccess } = props;
          const sessions = props.useSessions((snapshot) => snapshot);
          const statuses = props.useSessionStatus((snapshot) => snapshot);
          const workspaces = props.useWorkspaces((snapshot) => snapshot);
          const activePanel = props.usePanelInfo((info) => info.activePanelId);
          const canCreate = useRemoteAccess("session/create");
          const { getTriggerProps } = useContextMenu();
          const menu = getTriggerProps(viewMenu);

          const [query, setQuery] = React.useState("");
          const [mode, setMode] = React.useState<View>(view);
          const [showArchivedState, setShowArchivedState] = React.useState(showArchived);
          const [collapsed, setCollapsed] = React.useState<ReadonlySet<string>>(readCollapsed);
          const [limits, setLimits] = React.useState<Record<string, number>>({});
          const [paletteOpen, setPaletteOpen] = React.useState(false);
          const [now, setNow] = React.useState(() => Date.now());
          const listRef = React.useRef<HTMLDivElement | null>(null);
          const searchRef = React.useRef<HTMLInputElement | null>(null);

          React.useEffect(() => {
            const timer = window.setInterval(() => setNow(Date.now()), 60_000);
            return () => window.clearInterval(timer);
          }, []);

          React.useEffect(() => {
            const sync = () => {
              setMode(view);
              setShowArchivedState(showArchived);
            };
            listeners.add(sync);
            sync();
            return () => {
              listeners.delete(sync);
            };
          }, []);

          const pinned = workspaces.pinnedSessionIds ?? [];
          const groups = React.useMemo(
            () =>
              buildView(workspaces, sessions, {
                query,
                flat: mode === "recent",
                showArchived: showArchivedState,
                statuses,
                pinned,
              }),
            [workspaces, sessions, query, mode, showArchivedState, statuses, pinned],
          );
          const paletteSessions = React.useMemo(
            () =>
              buildView(workspaces, sessions, {
                query: "",
                flat: true,
                showArchived: false,
                statuses,
                pinned,
              }).flatMap((group) => group.sessions),
            [workspaces, sessions, statuses, pinned],
          );

          const total = countThreads(groups);
          const ready = sessions.phase === "ready" && workspaces.phase === "ready";
          const filtering = query.trim().length > 0;
          const archivedSet = React.useMemo(() => new Set(workspaces.archivedSessionIds), [workspaces.archivedSessionIds]);

          const open = React.useCallback((session: Session) => {
            ctx.uiWorkspace.openSession(session.id);
          }, []);

          const togglePin = async (session: Session, isPinned: boolean) => {
            try {
              await (isPinned ? ctx.uiWorkspace.unpinSession(session.id) : ctx.uiWorkspace.pinSession(session.id));
            } catch (error) {
              console.warn("thread pin failed:", error);
            }
          };

          const archiveThread = async (session: Session, isArchived: boolean) => {
            try {
              if (isArchived) await ctx.uiWorkspace.unarchiveSession(session.id);
              else await ctx.uiWorkspace.archiveSession(session.id);
            } catch {
              const title = session.displayTitle || "this thread";
              if (window.confirm("Stop running work and archive " + title + "?")) {
                await ctx.uiWorkspace.archiveSession(session.id, { stopActivity: true }).catch((error: unknown) => {
                  console.warn("thread archive failed:", error);
                });
              }
            }
          };

          const toggleGroup = (id: string) => {
            setCollapsed((previous) => {
              const next = new Set(previous);
              if (next.has(id)) next.delete(id);
              else next.add(id);
              writeCollapsed(next);
              return next;
            });
          };

          const moveFocus = (event: React.KeyboardEvent<HTMLElement>) => {
            const target = event.target as HTMLElement;
            if (target.closest("input")) return;
            const rows = Array.from(
              listRef.current?.querySelectorAll<HTMLButtonElement>(".dsh-threads-row-main") ?? [],
            );
            if (rows.length === 0) return;
            const current = rows.findIndex((row) => row === document.activeElement || row.contains(document.activeElement));
            if (event.key === "ArrowDown") {
              event.preventDefault();
              rows[Math.min(current + 1, rows.length - 1)]?.focus();
            } else if (event.key === "ArrowUp") {
              event.preventDefault();
              rows[Math.max(current - 1, 0)]?.focus();
            } else if (event.key === "Home") {
              event.preventDefault();
              rows[0]?.focus();
            } else if (event.key === "End") {
              event.preventDefault();
              rows.at(-1)?.focus();
            } else if (event.key === "/") {
              event.preventDefault();
              searchRef.current?.focus();
            } else if (event.key.toLowerCase() === "n" && !event.metaKey && !event.ctrlKey && !event.altKey) {
              event.preventDefault();
              if (canCreate) ctx.uiWorkspace.startSession();
            }
          };

          const menuTrigger = {
            ...menu,
            onKeyDown: (event: React.KeyboardEvent<HTMLElement>) => {
              if ((event.metaKey || event.ctrlKey) && event.key.toLowerCase() === "k") {
                event.preventDefault();
                setPaletteOpen(true);
                return;
              }
              menu.onKeyDown?.(event as never);
              moveFocus(event);
            },
            onContextMenu: (event: React.MouseEvent<HTMLElement>) => {
              if (!(event.target instanceof HTMLInputElement)) menu.onContextMenu?.(event as never);
            },
          };

          if (!wide) {
            return (
              <div className="dsh-threads-compact">
                <style>{css}</style>
                <button
                  type="button"
                  className="dsh-threads-tool"
                  aria-label="Expand sidebar"
                  title="Expand sidebar"
                  onClick={() => ctx.layout.toggleSidebar()}
                >
                  <Icon name="panel" />
                </button>
              </div>
            );
          }

          const renderRows = (rows: readonly Session[], project: string, nested: boolean) => (
            <ul className={nested ? "dsh-threads-list dsh-threads-list-nested" : "dsh-threads-list"}>
              {rows.map((session) => (
                <ThreadRow
                  key={session.id}
                  session={session}
                  project={project}
                  isActive={activePanel === null && Boolean(session.retainedBy.mainView)}
                  pinned={pinned.includes(session.id)}
                  archived={archivedSet.has(session.id)}
                  status={statuses.get(session.id)}
                  now={now}
                  useSessionAccess={useSessionAccess}
                  getTriggerProps={getTriggerProps}
                  onTogglePin={(target, isPinned) => void togglePin(target, isPinned)}
                  onArchive={(target, isArchived) => void archiveThread(target, isArchived)}
                  onOpen={open}
                />
              ))}
            </ul>
          );

          return (
            <div className="dsh-threads-frame">
              <nav className="dsh-threads" aria-label="Threads" {...menuTrigger}>
                <style>{css}</style>

                <div className="dsh-threads-search">
                  <Icon name="search" className="dsh-threads-search-icon" size={14} />
                  <input
                    ref={searchRef}
                    className="dsh-threads-search-input"
                    aria-label="Filter threads"
                    placeholder="Filter threads"
                    value={query}
                    onChange={(event) => setQuery(event.currentTarget.value)}
                    onKeyDown={(event) => {
                      if (event.key === "Escape") setQuery("");
                    }}
                  />
                  <kbd className="dsh-threads-kbd" aria-hidden="true">⌘K</kbd>
                </div>

                <div className="dsh-threads-body" ref={listRef}>
                  {!ready ? (
                    <ul className="dsh-threads-list" aria-hidden="true">
                      {[0, 1, 2, 3].map((index) => (
                        <li className="dsh-threads-skeleton" key={index} />
                      ))}
                    </ul>
                  ) : total === 0 ? (
                    <div className="dsh-threads-empty" role="status">
                      <Icon name="inbox" size={22} />
                      <strong>
                        {filtering ? "No matching threads" : showArchivedState ? "No archived threads" : "No threads yet"}
                      </strong>
                      <span>
                        {filtering
                          ? "Try a title, project or branch name."
                          : showArchivedState
                            ? "Archived threads appear here."
                            : "Start a thread and it will show up here."}
                      </span>
                      {!filtering && !showArchivedState && canCreate && (
                        <button type="button" className="dsh-threads-empty-action" onClick={() => ctx.uiWorkspace.startSession()}>
                          <Icon name="plus" size={13} /> New thread
                        </button>
                      )}
                    </div>
                  ) : mode === "recent" ? (
                    <>
                      <div className="dsh-threads-section">
                        <h2>Recently updated</h2>
                        {canCreate && (
                          <button
                            type="button"
                            className="dsh-threads-tool"
                            aria-label="New thread"
                            title="New thread"
                            onClick={() => ctx.uiWorkspace.startSession()}
                          >
                            <Icon name="plus" size={14} />
                          </button>
                        )}
                      </div>
                      {renderRows(groups[0]?.sessions ?? [], "", false)}
                    </>
                  ) : (
                    groups.map((group) => {
                      const isCollapsed = collapsed.has(group.id);
                      const state = groupState(group.sessions, { statuses, pinned });
                      const limit = limits[group.id] ?? 6;
                      const windowed = windowGroup(group.sessions, limit);
                      return (
                        <section className="dsh-threads-group" key={group.id} data-collapsed={isCollapsed ? "true" : "false"}>
                          <div className="dsh-threads-group-head">
                            <button
                              type="button"
                              className="dsh-threads-group-toggle"
                              aria-expanded={!isCollapsed}
                              onClick={() => toggleGroup(group.id)}
                            >
                              <Icon name="chevron" className="dsh-threads-chevron" size={12} />
                              <span className="dsh-threads-group-name" title={group.path ?? group.title}>
                                {group.title}
                              </span>
                            </button>
                            <span className="dsh-threads-group-state" aria-label={stateLabel(state)}>
                              {state.attention && <span className="dsh-threads-state-dot" data-tone={state.attention.tone} />}
                              <span
                                className="dsh-threads-group-count"
                                data-tone={state.attention?.tone}
                              >
                                {group.sessions.length}
                              </span>
                            </span>
                            {group.workspaceId !== undefined && (
                              <GroupAdd workspaceId={group.workspaceId} useWorkspaceAccess={useWorkspaceAccess} />
                            )}
                          </div>
                          {!isCollapsed && (
                            <>
                              {renderRows(windowed.visible, group.title, true)}
                              {windowed.hidden > 0 && (
                                <button
                                  type="button"
                                  className="dsh-threads-more"
                                  onClick={() =>
                                    setLimits((previous) => ({ ...previous, [group.id]: limit + 8 }))
                                  }
                                >
                                  Show {Math.min(windowed.hidden, 8)} more
                                </button>
                              )}
                            </>
                          )}
                        </section>
                      );
                    })
                  )}
                </div>

                <footer className="dsh-threads-footer">
                  <span className="dsh-threads-footer-count">
                    {ready ? total + " " + (total === 1 ? "thread" : "threads") : ""}
                  </span>
                  <span ref={setFooter} className="dsh-threads-footer-slot" />
                </footer>
              </nav>

              <QuickSwitcher
                open={paletteOpen}
                sessions={paletteSessions}
                statuses={statuses}
                pinned={pinned}
                onClose={() => setPaletteOpen(false)}
                onOpen={open}
              />
            </div>
          );
        }

        function stateLabel(state: { awaiting: number; running: number; unread: number }) {
          if (state.awaiting > 0) return state.awaiting + " awaiting you";
          if (state.running > 0) return state.running + " running";
          if (state.unread > 0) return state.unread + " finished";
          return "idle";
        }

        function GroupAdd({
          workspaceId,
          useWorkspaceAccess,
        }: {
          workspaceId: string;
          useWorkspaceAccess: SidebarProps["useWorkspaceAccess"];
        }) {
          const allowed = useWorkspaceAccess(workspaceId, "session/create");
          if (!allowed) return null;
          return (
            <button
              type="button"
              className="dsh-threads-tool dsh-threads-group-add"
              aria-label="New thread in this workspace"
              title="New thread"
              onClick={() => ctx.uiWorkspace.startSession(workspaceId)}
            >
              <Icon name="plus" size={14} />
            </button>
          );
        }

        ctx.slots.inject("sidebar.workspaces", () =>
          ctx.slots.register(
            { name: "sidebar.workspaces", id: "amirreza-ui-sidebar-left", priority: -1 },
            Threads,
          ),
        );
        ctx.slots.inject("settings.launcher", () =>
          ctx.slots.register(
            { name: "settings.launcher", id: "amirreza-ui-sidebar-left", priority: -1, locale: "settings" },
            SettingsLauncher,
          ),
        );
      },
    };
  },
});
