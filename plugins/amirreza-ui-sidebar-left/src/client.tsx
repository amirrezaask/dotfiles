import type { ComponentProps, ComponentType, HTMLAttributes, ReactNode } from "react";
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

const views = [
  { id: "workspace", label: "Group by workspace" },
  { id: "recent", label: "Recently updated" },
] as const;

type View = (typeof views)[number]["id"];

type MenuTrigger = Pick<HTMLAttributes<HTMLElement>, "onContextMenu" | "onKeyDown" | "tabIndex">;

type MenuTarget =
  | typeof viewMenu
  | {
      kind: "session";
      value: { sessionId: string; displayTitle: string };
    };

type SidebarProps = {
  collapsed: boolean;
  drawer: boolean;
  useContextMenu(): { getTriggerProps(target: MenuTarget): MenuTrigger };
  useSessions: Selector<SessionList>;
  useSessionStatus: Selector<ReadonlyMap<string, SessionStatus>>;
  useWorkspaces: Selector<WorkspaceList>;
  usePanelInfo: Selector<{ activePanelId: string | null }>;
};

type Dispose = () => void;

type ClientContext = {
  effect(setup: () => Dispose, name: string): void;
  contextMenus: {
    register(contribution: {
      id: string;
      target: typeof viewMenu.kind;
      order: number;
      resolve(): { id: string; label: string; disabled: boolean; run(): void }[];
    }): Dispose;
  };
  coreUi: {
    Button: ComponentType<ComponentProps<"button">>;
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
    SidebarGroup: ComponentType<ComponentProps<"details"> & { label: ReactNode }>;
  };
  slots: {
    inject(slot: string, register: () => Dispose): Dispose;
    register<P>(
      options: { name: string; id: string; priority?: number },
      component: ComponentType<P>,
    ): Dispose;
  };
  layout: { toggleSidebar(): void };
  uiWorkspace: { openSession(id: string): void };
};

declare const window: Window & {
  __ModuleLoader__: {
    load(plugin: {
      id: string;
      factory(require: (id: "react") => typeof import("react")): {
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

    const icons = {
      panel: "M3 4h14v12H3z M8 4v12",
      folder: "M2 6a1 1 0 0 1 1-1h5l2 2h7a1 1 0 0 1 1 1v7a1 1 0 0 1-1 1H3a1 1 0 0 1-1-1z",
      branch:
        "M6 7v6m8-5v1a5 5 0 0 1-5 5H8 M6 7a2 2 0 1 0 0-4 2 2 0 0 0 0 4zm0 10a2 2 0 1 0 0-4 2 2 0 0 0 0 4zm8-9a2 2 0 1 0 0-4 2 2 0 0 0 0 4z",
      chevron: "m6 8 4 4 4-4",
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

    return {
      inject: ["slots", "layout", "uiWorkspace", "coreUi", "contextMenus"],
      apply(ctx) {
        const { Button, SearchInput, SidebarThreadCard, SidebarGroup } = ctx.coreUi;
        let view: View = "workspace";
        const listeners = new Set<() => void>();
        const getView = () => view;

        function subscribe(listener: () => void) {
          listeners.add(listener);

          return () => {
            listeners.delete(listener);
          };
        }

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

                    for (const listener of listeners) listener();
                  },
                })),
            }),
          "Threads: view options",
        );

        function Threads({
          collapsed,
          drawer,
          useContextMenu,
          useSessions,
          useSessionStatus,
          useWorkspaces,
          usePanelInfo,
        }: SidebarProps) {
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

          const compact = collapsed && !drawer;
          const openDrawer = drawer && !collapsed;
          const toggleLabel = compact ? "Expand Threads" : "Collapse Threads";
          const frameRef = React.useRef<HTMLDivElement>(null);

          React.useEffect(() => {
            if (!openDrawer) return;

            const opener = document.querySelector<HTMLElement>("[data-sidebar-opener]");

            const frame = window.requestAnimationFrame(() => {
              frameRef.current?.querySelector<HTMLButtonElement>("[data-threads-toggle]")?.focus();
            });

            return () => {
              window.cancelAnimationFrame(frame);
              window.requestAnimationFrame(() => {
                if (document.activeElement === document.body) opener?.focus();
              });
            };
          }, [openDrawer]);

          function renderRows(rows: readonly Session[]) {
            return (
              <ul className={flat ? "dsh-threads-list dsh-threads-list-flat" : "dsh-threads-list"}>
                {rows.map((session) => {
                  const active = panel === null && Boolean(session.retainedBy.mainView);

                  const label = session.displayTitle || "New thread";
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
                        {...getTriggerProps({
                          kind: "session",
                          value: { sessionId: session.id, displayTitle: label },
                        })}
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
                    </li>
                  );
                })}
              </ul>
            );
          }

          return (
            <div
              ref={frameRef}
              className="dsh-threads-frame"
              role={openDrawer ? "dialog" : undefined}
              aria-label={openDrawer ? "Threads sidebar" : undefined}
              aria-modal={openDrawer || undefined}
              data-shortcut-modal={openDrawer ? "sidebar" : undefined}
              onKeyDown={(event) => {
                if (!openDrawer || event.key !== "Escape" || event.defaultPrevented) return;
                event.preventDefault();
                ctx.layout.toggleSidebar();
              }}
            >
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
                    data-threads-toggle=""
                    aria-label={toggleLabel}
                    title={toggleLabel}
                    aria-expanded={!collapsed}
                    onClick={() => ctx.layout.toggleSidebar()}
                  >
                    <Icon name="panel" />
                  </Button>
                </header>
                {!compact && (
                  <>
                    <div className="dsh-threads-body">
                      <h2 className="dsh-threads-section">
                        {filtering ? "Search results" : flat ? "Recently updated" : "Projects"}
                        <span>{ready ? (flat ? count : groups.length) : "–"}</span>
                      </h2>
                      {!ready ? (
                        <p className="dsh-threads-empty" role="status">
                          Loading threads…
                        </p>
                      ) : groups.length === 0 ? (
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
                            label={
                              <>
                                <Icon name="chevron" />
                                <Icon name="folder" />
                                <span
                                  className="dsh-threads-name"
                                  title={group.path ?? group.title}
                                >
                                  {group.title}
                                </span>
                                <span className="dsh-threads-count">{group.sessions.length}</span>
                              </>
                            }
                          >
                            {renderRows(group.sessions)}
                          </SidebarGroup>
                        ))
                      )}
                    </div>
                    <footer className="dsh-threads-footer">
                      {ready && `${count} ${count === 1 ? "thread" : "threads"}`}
                    </footer>
                  </>
                )}
              </nav>
            </div>
          );
        }

        ctx.slots.inject("sidebar", () =>
          ctx.slots.register(
            { name: "sidebar", id: "amirreza-ui-sidebar-left", priority: -1 },
            Threads,
          ),
        );
      },
    };
  },
});
