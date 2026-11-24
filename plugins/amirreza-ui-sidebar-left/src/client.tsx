import type { ComponentProps, ComponentType, HTMLAttributes, ReactNode } from "react";
import {
  FISH_LOGO,
  WORDMARK_BADGE,
  WORDMARK_BADGE_CLIP,
  WORDMARK_BADGE_PATHS,
  WORDMARK_PATHS,
  WORDMARK_VIEWBOX,
} from "./brand.ts";
import {
  groupThreads,
  recentlyUpdated,
  recordedBranch,
  threadActivity,
  threadAge,
  workspaceMark,
  type Session,
  type SessionList,
  type SessionStatus,
  type WorkspaceList,
} from "./threads.ts";
import css from "./sidebar.css";

type Selector<Value> = <Selected>(select: (value: Value) => Selected) => Selected;

const viewMenu = { kind: "amirreza-ui-sidebar-left.view", value: {} } as const;

/** Profile entry id; also the settings namespace carrying the saved view. */
const ENTRY_ID = "amirreza-ui-sidebar-left";

const views = [
  { id: "workspace", label: "Group by workspace" },
  { id: "recent", label: "Recently updated" },
] as const;

type View = (typeof views)[number]["id"];

type MenuTrigger = Pick<HTMLAttributes<HTMLElement>, "onContextMenu" | "onKeyDown" | "tabIndex">;

type SessionTarget = {
  kind: "session";
  value: { sessionId: string; displayTitle: string };
};

type MenuTarget = typeof viewMenu | SessionTarget;

/** Settings section this plugin owns. */
type ThreadsSettings = {
  /** Saved Threads view. */
  view?: string;
};

/** Sync state of one settings namespace. */
type ConfigFormSnapshot<T> = {
  status: "loading" | "ready" | "unavailable";
  value: T | undefined;
};

/** Client-side settings namespace shared with the Host Config. */
type ConfigForm<T> = {
  getSnapshot(): ConfigFormSnapshot<T>;
  subscribe(listener: () => void): () => void;
  set(field: string, value: unknown): Promise<boolean>;
};

type SidebarProps = {
  wide: boolean;
  useContextMenu(): { getTriggerProps(target: MenuTarget): MenuTrigger };
  useRemoteAccess(action: "session/create"): boolean;
  useSessionAccess(sessionId: string, action: "workspace/archiveSession"): boolean;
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
    Button: ComponentType<ComponentProps<"button"> & { size?: "icon-sm" | "xs" }>;
    SearchInput: ComponentType<Omit<ComponentProps<"input">, "type">>;
    SidebarThreadCard: ComponentType<
      ComponentProps<"button"> & {
        title: string;
        workspace: string;
        badge: { initials: string; tone: number };
        activity: ReactNode;
        detail?: ReactNode;
        isActive?: boolean;
      }
    >;
    SidebarGroup: ComponentType<
      ComponentProps<"details"> & { label: ReactNode; action?: ReactNode }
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
  uiWorkspace: { openSession(id: string): void; startSession(workspaceId?: string): void };
};

declare const window: Window & {
  __ModuleLoader__: {
    load(plugin: {
      id: string;
      factory(require: {
        (id: "react"): typeof import("react");
        (id: "react-dom"): { createPortal(children: ReactNode, container: Element): ReactNode };
      }): {
        inject: string[];
        apply(ctx: ClientContext): void;
      };
    }): void;
  };
};

window.__ModuleLoader__.load({
  id: "@local/amirreza-ui-sidebar-left",
  factory(require) {
    const React = require("react");
    const { createPortal } = require("react-dom");

    const icons = {
      panel: "M3 4h14v12H3z M8 4v12",
      settings:
        "M8 3h4l.7 2.1 2 .9 2.1-.7 2 3.4-1.5 1.7v2.2l1.5 1.7-2 3.4-2.1-.7-2 .9L12 20H8l-.7-2.1-2-.9-2.1.7-2-3.4 1.5-1.7v-2.2L1.2 8.7l2-3.4 2.1.7 2-.9z M13 11.5a3 3 0 1 1-6 0 3 3 0 0 1 6 0z",
      folder: "M2 6a1 1 0 0 1 1-1h5l2 2h7a1 1 0 0 1 1 1v7a1 1 0 0 1-1 1H3a1 1 0 0 1-1-1z",
      branch:
        "M6 7v6m8-5v1a5 5 0 0 1-5 5H8 M6 7a2 2 0 1 0 0-4 2 2 0 0 0 0 4zm0 10a2 2 0 1 0 0-4 2 2 0 0 0 0 4zm8-9a2 2 0 1 0 0-4 2 2 0 0 0 0 4z",
      chevron: "m6 8 4 4 4-4",
      plus: "M10 4v12M4 10h12",
      archive: "M3 3h14v4H3z M4.5 7v10h11V7 M8 10.5h4",
    };

    function Icon({ name }: { name: keyof typeof icons }) {
      return (
        <svg
          aria-hidden="true"
          width="16"
          height="16"
          viewBox="0 0 20 20"
          fill="none"
          stroke="currentColor"
          strokeWidth="1.5"
          strokeLinecap="round"
          strokeLinejoin="round"
          className={`dsh-threads-${name}`}
        >
          <path d={icons[name]} />
        </svg>
      );
    }

    /** Stock sidebar brand: the whale mark beside the DEEPSEEK HARNESS wordmark. */
    function HarnessLogo() {
      const size = 24;

      return (
        <span className="dsh-threads-brand-logo" aria-hidden="true">
          <svg
            width={size}
            height={(size * FISH_LOGO.height) / FISH_LOGO.width}
            viewBox={FISH_LOGO.viewBox}
            fill="none"
          >
            <path d={FISH_LOGO.path} fill="currentColor" />
          </svg>
          <svg
            width={(size * WORDMARK_VIEWBOX.width) / WORDMARK_VIEWBOX.height}
            height={size}
            viewBox={`${WORDMARK_VIEWBOX.x} 0 ${WORDMARK_VIEWBOX.width} ${WORDMARK_VIEWBOX.height}`}
            fill="none"
          >
            {WORDMARK_PATHS.map((path, index) => (
              <path key={index} d={path} fill="currentColor" />
            ))}
            <rect {...WORDMARK_BADGE} fill="currentColor" />
            <g clipPath={`url(#${WORDMARK_BADGE_CLIP.id})`}>
              {WORDMARK_BADGE_PATHS.map((path, index) => (
                <path key={index} d={path} fill="var(--dsw-alias-label-primary-inverted)" />
              ))}
            </g>
            <defs>
              <clipPath id={WORDMARK_BADGE_CLIP.id}>
                <rect
                  x={WORDMARK_BADGE_CLIP.x}
                  y={WORDMARK_BADGE_CLIP.y}
                  width={WORDMARK_BADGE_CLIP.width}
                  height={WORDMARK_BADGE_CLIP.height}
                  fill="white"
                />
              </clipPath>
            </defs>
          </svg>
        </span>
      );
    }

    return {
      inject: ["slots", "layout", "uiWorkspace", "coreUi", "contextMenus"],
      apply(ctx) {
        const { Button, SearchInput, SidebarThreadCard, SidebarGroup } = ctx.coreUi;
        let view: View = "workspace";
        let adjusted = false;
        let form: ConfigForm<ThreadsSettings> | undefined;
        const listeners = new Set<() => void>();
        const getView = () => view;
        const isView = (value: unknown): value is View => views.some(({ id }) => id === value);

        function subscribe(listener: () => void) {
          listeners.add(listener);

          return () => {
            listeners.delete(listener);
          };
        }

        ctx.inject(["configForms"], (scope) => {
          form = scope.configForms.get<ThreadsSettings>(ENTRY_ID);

          const adopt = () => {
            if (adjusted) return;

            const snapshot = form?.getSnapshot();

            if (snapshot?.status !== "ready" || snapshot.value === undefined) return;
            if (!isView(snapshot.value.view) || snapshot.value.view === view) return;

            view = snapshot.value.view;

            for (const listener of listeners) listener();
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
              resolve: () =>
                views.map(({ id, label }) => ({
                  id,
                  label: view === id ? `${label} (current)` : label,
                  disabled: view === id,
                  run() {
                    view = id;
                    adjusted = true;

                    for (const listener of listeners) listener();

                    void form?.set("view", id).catch(() => undefined);
                  },
                })),
            }),
          "Threads: view options",
        );

        // Settings remains owned by DSH; only its trigger moves into our footer.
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

        function SettingsLauncher({
          t,
          openSettings,
          settingsOpen,
          settingsShortcut,
        }: SettingsLauncherProps) {
          const target = React.useSyncExternalStore(subscribeFooter, getFooter);
          const label = t("trigger");

          if (!target) return null;

          return createPortal(
            <Button
              aria-label={label}
              title={label}
              aria-haspopup="dialog"
              aria-expanded={settingsOpen}
              aria-keyshortcuts={settingsShortcut?.aria}
              onClick={() => openSettings()}
            >
              <Icon name="settings" />
            </Button>,
            target,
          );
        }

        function WorkspaceNew({
          workspaceId,
          title,
          useWorkspaceAccess,
        }: {
          workspaceId: string;
          title: string;
          useWorkspaceAccess: SidebarProps["useWorkspaceAccess"];
        }) {
          const allowed = useWorkspaceAccess(workspaceId, "session/create");
          const label = `New thread in ${title}`;

          if (!allowed) return null;

          return (
            <Button
              size="xs"
              aria-label={label}
              title={label}
              onClick={() => ctx.uiWorkspace.startSession(workspaceId)}
            >
              <Icon name="plus" />
            </Button>
          );
        }

        function ThreadArchive({
          target,
          useSessionAccess,
        }: {
          target: SessionTarget;
          useSessionAccess: SidebarProps["useSessionAccess"];
        }) {
          const allowed = useSessionAccess(target.value.sessionId, "workspace/archiveSession");

          if (!allowed) return null;

          async function archive() {
            // Run the same action as the native menu, including Undo and active-work confirmation.
            const menu = ctx.contextMenus.resolve(target);

            try {
              const findArchive = () =>
                menu.source.getSnapshot().find((item) => item.commandId === "session.archive");

              const immediate = findArchive();

              if (immediate) menu.select(immediate.id);
              else {
                await menu.ready;

                const action = findArchive();

                if (action) menu.select(action.id);
              }
            } finally {
              menu.dispose();
            }
          }

          return (
            <Button
              className="dsh-threads-archive"
              size="xs"
              aria-label={`Archive thread: ${target.value.displayTitle}`}
              title="Archive thread"
              onClick={() => void archive()}
            >
              <Icon name="archive" />
            </Button>
          );
        }

        function Threads({
          wide,
          useContextMenu,
          useRemoteAccess,
          useSessionAccess,
          useWorkspaceAccess,
          useSessions,
          useSessionStatus,
          useWorkspaces,
          usePanelInfo,
        }: SidebarProps) {
          const canStart = useRemoteAccess("session/create");
          const sessions = useSessions((snapshot) => snapshot);
          const statuses = useSessionStatus((snapshot) => snapshot);
          const workspaces = useWorkspaces((snapshot) => snapshot);
          const panel = usePanelInfo((info) => info.activePanelId);
          const [query, setQuery] = React.useState("");
          const flat = React.useSyncExternalStore(subscribe, getView) === "recent";
          const { getTriggerProps } = useContextMenu();
          const menu = getTriggerProps(viewMenu);
          const ready = sessions.phase === "ready" && workspaces.phase === "ready";

          const groups = React.useMemo(
            () => groupThreads(workspaces, sessions, query),
            [workspaces, sessions, query],
          );

          const filtering = query.trim().length > 0;

          const workspaceByThread = new Map(
            groups.flatMap((group) =>
              group.sessions.map((session) => [session.id, group.title] as const),
            ),
          );

          const count = workspaceByThread.size;
          const now = Date.now();

          const compact = !wide;
          const toggleLabel = compact ? "Expand Threads" : "Collapse Threads";

          function renderRows(rows: readonly Session[]) {
            return (
              <ul className={flat ? "dsh-threads-list dsh-threads-list-flat" : "dsh-threads-list"}>
                {rows.map((session) => {
                  const active = panel === null && Boolean(session.retainedBy.mainView);

                  const label = session.displayTitle || "New thread";

                  const target: SessionTarget = {
                    kind: "session",
                    value: { sessionId: session.id, displayTitle: label },
                  };

                  const workspace = workspaceByThread.get(session.id) ?? "Other threads";
                  const mark = workspaceMark(workspace);
                  const updated = new Date(session.updatedAt);
                  const folder = session.cwd?.split(/[/\\]/u).filter(Boolean).at(-1);
                  const activity = threadActivity(session, statuses.get(session.id));
                  const branch = recordedBranch(session);
                  const detail = branch ?? (folder === workspace ? undefined : folder);

                  return (
                    <li key={session.id}>
                      <SidebarThreadCard
                        {...getTriggerProps(target)}
                        isActive={active}
                        aria-current={active ? "page" : undefined}
                        title={label}
                        workspace={workspace}
                        badge={mark}
                        activity={
                          activity ? (
                            <span className="dsh-core-ui-thread-status" data-tone={activity.tone}>
                              {activity.label}
                            </span>
                          ) : (
                            <time dateTime={updated.toISOString()} title={updated.toLocaleString()}>
                              {threadAge(session.updatedAt, now)}
                            </time>
                          )
                        }
                        detail={
                          detail && (
                            <>
                              <Icon name={branch ? "branch" : "folder"} />
                              <span
                                className="dsh-core-ui-thread-text"
                                title={branch ?? session.cwd}
                              >
                                {detail}
                              </span>
                            </>
                          )
                        }
                        onClick={() => ctx.uiWorkspace.openSession(session.id)}
                      />
                      <ThreadArchive target={target} useSessionAccess={useSessionAccess} />
                    </li>
                  );
                })}
              </ul>
            );
          }

          return (
            <div className="dsh-threads-frame">
              <nav
                {...menu}
                className="dsh-threads"
                aria-label="Threads"
                data-compact={compact}
                onContextMenu={(event) => {
                  if (!(event.target instanceof HTMLInputElement)) menu.onContextMenu?.(event);
                }}
                onKeyDown={(event) => {
                  if (!(event.target instanceof HTMLInputElement)) menu.onKeyDown?.(event);
                }}
              >
                <style>{css}</style>
                <div className="dsh-threads-titlebar" data-window-drag="" aria-hidden="true" />
                {!compact && (
                  <div className="dsh-threads-brand" data-window-drag="">
                    <HarnessLogo />
                  </div>
                )}
                <header className="dsh-threads-header">
                  {!compact && (
                    <SearchInput
                      aria-label="Search threads"
                      placeholder="Search threads…"
                      value={query}
                      onChange={(event) => setQuery(event.currentTarget.value)}
                    />
                  )}
                  <Button
                    data-modal-autofocus=""
                    data-sidebar-toggle=""
                    aria-label={toggleLabel}
                    title={toggleLabel}
                    aria-expanded={wide}
                    onClick={() => ctx.layout.toggleSidebar()}
                  >
                    <Icon name="panel" />
                  </Button>
                </header>
                {!compact && (
                  <div className="dsh-threads-body">
                    <div className="dsh-threads-section">
                      <h2>
                        {filtering ? "Search results" : flat ? "Recently updated" : "Projects"}
                      </h2>
                      {flat ? (
                        canStart && (
                          <Button
                            size="xs"
                            aria-label="New thread"
                            title="New thread"
                            onClick={() => ctx.uiWorkspace.startSession()}
                          >
                            <Icon name="plus" />
                          </Button>
                        )
                      ) : (
                        <span>{ready ? groups.length : "–"}</span>
                      )}
                    </div>
                    {!ready ? (
                      <p className="dsh-threads-empty" role="status">
                        Loading threads…
                      </p>
                    ) : (flat ? count === 0 : groups.length === 0) ? (
                      <div className="dsh-threads-empty" role="status">
                        <strong>{filtering ? "No matching threads" : "No threads yet"}</strong>
                        {filtering
                          ? "Try a thread title or project name."
                          : "Your threads will appear here."}
                      </div>
                    ) : flat ? (
                      renderRows(recentlyUpdated(groups))
                    ) : (
                      groups.map((group) => (
                        <SidebarGroup
                          key={`${group.id}:${filtering}`}
                          open
                          className="dsh-threads-group"
                          action={
                            group.workspaceId !== undefined && (
                              <WorkspaceNew
                                workspaceId={group.workspaceId}
                                title={group.title}
                                useWorkspaceAccess={useWorkspaceAccess}
                              />
                            )
                          }
                          label={
                            <>
                              <Icon name="chevron" />
                              <Icon name="folder" />
                              <span className="dsh-threads-name" title={group.path ?? group.title}>
                                {group.title}
                              </span>
                              <span className="dsh-threads-count">{group.sessions.length}</span>
                            </>
                          }
                        >
                          {group.sessions.length > 0 && renderRows(group.sessions)}
                        </SidebarGroup>
                      ))
                    )}
                  </div>
                )}
                <footer className="dsh-threads-footer">
                  {wide && <span>{ready && `${count} ${count === 1 ? "thread" : "threads"}`}</span>}
                  <span ref={setFooter} />
                </footer>
              </nav>
            </div>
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
            {
              name: "settings.launcher",
              id: "amirreza-ui-sidebar-left",
              priority: -1,
              locale: "settings",
            },
            SettingsLauncher,
          ),
        );
      },
    };
  },
});
