import type { ComponentProps, ComponentType, ReactNode } from "react";
import {
  buildBoard,
  chooseWorkspace,
  projectThreadCount,
  readStoredProject,
  recordedBranch,
  storeProject,
  threadActivity,
  threadAge,
  workspaceMark,
  type BoardCard,
  type SessionList,
  type SessionStatus,
  type WorkspaceList,
} from "./board.ts";
import css from "./kanban.css";

type Selector<Value> = <Selected>(select: (value: Value) => Selected) => Selected;

type Dispose = () => void;

type SessionReference = {
  readonly sessionId: string;
  readonly ready: Promise<unknown>;
  release(): void;
};

type DrawerState = {
  reference: SessionReference | undefined;
  sessionId: string | undefined;
};

type Observable<Value> = {
  getSnapshot(): Value;
  subscribe(listener: () => void): () => void;
};

type SessionSnapshot = {
  running: boolean;
  blank: boolean;
  awaitingFirstTurn: boolean;
  promptAttempted: boolean;
  openState: "cold" | "loading" | "open" | "error";
};

type ConversationSnapshot = {
  activeTargets: ReadonlySet<string>;
};

type BoardProps = {
  renderSlot(slot: string, owner?: Record<string, unknown>): ReactNode;
  SessionProvider: ComponentType<{ session: SessionReference; children?: ReactNode }>;
  useSessions: Selector<SessionList>;
  useWorkspaces: Selector<WorkspaceList>;
  useSessionStatus: Selector<ReadonlyMap<string, SessionStatus>>;
};

type DrawerProps = {
  renderFactorySlot(
    name: string,
    owner: Record<string, unknown>,
    options?: { slots?: Record<string, ComponentType<any>> },
  ): ReactNode;
  useSessions: Selector<SessionList>;
  useSession: Selector<SessionSnapshot>;
  useConversation: Selector<ConversationSnapshot>;
  sessionId: string;
};

type ClientContext = {
  effect(setup: () => Dispose, name: string): void;
  inject(
    deps: string[],
    callback: (scope: { uiAnimations: { play(preset: string, element: HTMLElement): void } }) => void,
  ): void;
  slots: {
    inject(slot: string, register: () => Dispose): Dispose;
    register<P>(
      options: {
        name: string;
        key?: string;
        id?: string;
        order?: number;
        priority?: number;
        label?: string | (() => string);
        children?: Record<string, { kind: string; scope: string }>;
      },
      component: ComponentType<P>,
    ): Dispose;
  };
  layout: {
    selectPanel(panelId: string | null): void;
    toggleSidebar(): void;
    panelInfo: Observable<{ activePanelId: string | null }>;
  };
  sessions: {
    retain(sessionId: string, options: { source: string }): SessionReference;
  };
  uiWorkspace: {
    openSession(sessionId: string): void;
  };
  coreUi: {
    Button: ComponentType<
      ComponentProps<"button"> & { size?: "icon-sm" | "xs"; variant?: "ghost" | "secondary" }
    >;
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
  };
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
  id: "@local/amirreza-ui-kanban",
  factory(require) {
    const React = require("react");
    const { createPortal } = require("react-dom");

    const icons = {
      board: "M3 3h4v14H3z M8 3h4v9H8z M13 3h4v11h-4z",
      branch:
        "M6 7v6m8-5v1a5 5 0 0 1-5 5H8 M6 7a2 2 0 1 0 0-4 2 2 0 0 0 0 4zm0 10a2 2 0 1 0 0-4 2 2 0 0 0 0 4zm8-9a2 2 0 1 0 0-4 2 2 0 0 0 0 4z",
      chat: "M3 4h14v9H8l-3 3v-3H3z",
      chevron: "m6 8 4 4 4-4",
      check: "m4 10 4 4 8-9",
      close: "M5 5l10 10M15 5L5 15",
      expand: "M3 8V3h5 M12 3h5v5 M17 12v5h-5 M8 17H3v-5",
      folder: "M2 6a1 1 0 0 1 1-1h5l2 2h7a1 1 0 0 1 1 1v7a1 1 0 0 1-1 1H3a1 1 0 0 1-1-1z",
      panel: "M3 4h14v12H3z M8 4v12",
    } as const;

    function Icon({ name, size = 16 }: { name: keyof typeof icons; size?: number }) {
      return (
        <svg
          aria-hidden="true"
          width={size}
          height={size}
          viewBox="0 0 20 20"
          fill="none"
          stroke="currentColor"
          strokeWidth="1.5"
          strokeLinecap="round"
          strokeLinejoin="round"
          className="ak-icon"
        >
          <path d={icons[name]} />
        </svg>
      );
    }

    return {
      inject: ["slots", "layout", "sessions", "uiWorkspace", "coreUi"],
      apply(ctx) {
        const { Button, SearchInput, SidebarThreadCard } = ctx.coreUi;
        let playDrawer: ((element: HTMLElement) => void) | undefined;

        ctx.inject(["uiAnimations"], (scope) => {
          playDrawer = (element) => scope.uiAnimations.play("drawer", element);
        });

        let drawerReference: SessionReference | undefined;
        let drawerSessionId: string | undefined;
        let drawerOpener: HTMLElement | null = null;
        let drawerSnapshot: DrawerState = { reference: undefined, sessionId: undefined };
        const drawerListeners = new Set<() => void>();

        const drawerSource: Observable<DrawerState> = {
          getSnapshot: () => drawerSnapshot,
          subscribe(listener) {
            drawerListeners.add(listener);

            return () => {
              drawerListeners.delete(listener);
            };
          },
        };

        function publishDrawer(): void {
          drawerSnapshot = { reference: drawerReference, sessionId: drawerSessionId };

          for (const listener of drawerListeners) listener();
        }

        function releaseDrawer(): void {
          const target = drawerOpener;
          const reference = drawerReference;

          drawerOpener = null;
          drawerReference = undefined;
          drawerSessionId = undefined;
          publishDrawer();

          // Let React unmount the provider before the retained Session scope
          // goes away, then restore focus once the board is no longer inert.
          window.requestAnimationFrame(() => {
            if (target?.isConnected) target.focus();
            reference?.release();
          });
        }

        function openThread(sessionId: string): boolean {
          if (drawerSessionId === sessionId) return true;

          const opener = document.activeElement;

          drawerOpener = opener instanceof HTMLElement ? opener : null;

          let reference: SessionReference;

          try {
            reference = ctx.sessions.retain(sessionId, { source: "kanban" });
          } catch (error) {
            console.error("[amirreza-ui-kanban] could not open the thread", error);

            return false;
          }

          void reference.ready.catch((error: unknown) => {
            console.error("[amirreza-ui-kanban] opening the thread failed", error);
          });

          const previous = drawerReference;

          drawerReference = reference;
          drawerSessionId = sessionId;
          publishDrawer();

          if (previous !== undefined) {
            window.requestAnimationFrame(() => previous.release());
          }

          return true;
        }

        function FixedChatView(props: {
          renderSlot(slot: string, owner: Record<string, unknown>): ReactNode;
        }) {
          return <>{props.renderSlot("conversation.session", { view: "chat" })}</>;
        }

        function KanbanDrawer({
          renderFactorySlot,
          useSession,
          useConversation,
          useSessions,
          sessionId,
        }: DrawerProps) {
          const session = useSession((value) => value);
          const conversation = useConversation((value) => value);
          const summaryBlank = useSessions((state) => state.byId[sessionId]?.blank);
          const blank = session?.blank ?? true;
          const awaitingFirstTurn = session?.awaitingFirstTurn ?? false;
          const running = session?.running ?? false;
          const promptAttempted = session?.promptAttempted ?? false;
          const openState = session?.openState ?? "loading";
          const active =
            (conversation?.activeTargets.size ?? 0) > 0 ||
            (!blank && !awaitingFirstTurn) ||
            running;
          const shellPhase = active ? "active" : promptAttempted ? "engaging" : "blank";
          const settling =
            shellPhase === "blank" && openState === "loading" && summaryBlank !== true;
          const hero = shellPhase === "blank" && (openState === "open" || summaryBlank === true);
          const phase = settling ? "settling" : hero ? "hero" : "active";

          return (
            <div className="ak-drawer-body" data-amirreza-kanban-conversation="">
              {renderFactorySlot(
                "conversation.content",
                { variant: "embedded", phase, hero },
                { slots: { views: FixedChatView } },
              )}
            </div>
          );
        }

        function DrawerHost({
          title,
          subtitle,
          running,
          openInChat,
          close,
          children,
        }: {
          title: string;
          subtitle: string;
          running: boolean;
          openInChat: () => void;
          close: () => void;
          children: ReactNode;
        }) {
          const drawer = React.useRef<HTMLDivElement>(null);
          const runningRef = React.useRef(running);

          runningRef.current = running;

          React.useLayoutEffect(() => {
            const element = drawer.current;

            if (element === null) return;

            element.focus({ preventScroll: true });
            playDrawer?.(element);

            const onKeyDown = (event: KeyboardEvent) => {
              if (event.key === "Tab") {
                const focusable = [
                  ...element.querySelectorAll<HTMLElement>(
                    'a[href], button:not([disabled]), input:not([disabled]), textarea:not([disabled]), select:not([disabled]), [contenteditable="true"], [tabindex]:not([tabindex="-1"])',
                  ),
                ].filter((candidate) => candidate.offsetParent !== null || candidate === document.activeElement);

                if (focusable.length === 0) return;

                const first = focusable[0];
                const last = focusable[focusable.length - 1];

                if (document.activeElement === element) {
                  event.preventDefault();
                  (event.shiftKey ? last : first)?.focus();

                  return;
                }

                if (!event.shiftKey && document.activeElement === last) {
                  event.preventDefault();
                  first?.focus();
                } else if (event.shiftKey && document.activeElement === first) {
                  event.preventDefault();
                  last?.focus();
                }

                return;
              }

              if (event.key !== "Escape" || event.defaultPrevented) return;
              if (document.querySelector('dialog[open], [role="menu"], [role="listbox"]') !== null)
                return;

              // The stock Conversation uses Esc Esc to stop a running turn; while
              // one is live, keep Escape inside its transcript and composer.
              const conversation = element.querySelector("[data-conversation-content]");

              if (
                runningRef.current &&
                conversation?.contains(document.activeElement) === true
              )
                return;

              event.preventDefault();
              close();
            };

            document.addEventListener("keydown", onKeyDown);

            return () => {
              document.removeEventListener("keydown", onKeyDown);
            };
          }, [close]);

          return (
            <>
              <div className="ak-drawer-backdrop" aria-hidden="true" onClick={close} />
              <div
                ref={drawer}
                className="ak-drawer"
                role="dialog"
                aria-modal="true"
                aria-label={title}
                tabIndex={-1}
              >
                <header className="ak-drawer-header">
                  <div className="ak-drawer-heading">
                    <span className="ak-drawer-eyebrow">{subtitle}</span>
                    <h2 className="ak-drawer-title">{title}</h2>
                  </div>
                  <div className="ak-drawer-actions">
                    <Button
                      className="ak-drawer-close"
                      size="icon-sm"
                      aria-label="Open thread in the full chat"
                      title="Open in full chat"
                      onClick={openInChat}
                    >
                      <Icon name="expand" />
                    </Button>
                    <Button
                      className="ak-drawer-close"
                      size="icon-sm"
                      aria-label="Close thread"
                      title="Close"
                      onClick={close}
                    >
                      <Icon name="close" />
                    </Button>
                  </div>
                </header>
                {children}
              </div>
            </>
          );
        }

        function KanbanBoard({
          renderSlot,
          SessionProvider,
          useSessions,
          useWorkspaces,
          useSessionStatus,
        }: BoardProps) {
          const sessions = useSessions((value) => value);
          const workspaces = useWorkspaces((value) => value);
          const statuses = useSessionStatus((value) => value);
          const drawer = React.useSyncExternalStore(
            drawerSource.subscribe,
            drawerSource.getSnapshot,
          );
          const [stored, setStored] = React.useState<string | undefined>(readStoredProject);
          const [query, setQuery] = React.useState("");
          const [menuOpen, setMenuOpen] = React.useState(false);
          const [notice, setNotice] = React.useState<string | null>(null);
          const [now, setNow] = React.useState(() => Date.now());
          const menu = React.useRef<HTMLDivElement>(null);
          const trigger = React.useRef<HTMLSpanElement>(null);

          const projectId = chooseWorkspace(workspaces, stored, sessions);
          const project = workspaces.items.find((item) => item.workspaceId === projectId);
          const ready = workspaces.phase === "ready" && sessions.phase === "ready";
          const mark = workspaceMark(project?.title ?? "Projects");
          const drawerRunning =
            drawer.sessionId === undefined
              ? false
              : (statuses.get(drawer.sessionId)?.running ?? false);

          React.useEffect(() => {
            if (projectId === undefined || projectId === stored) return;

            setStored(projectId);
            storeProject(projectId);
          }, [projectId, stored]);

          React.useEffect(() => {
            const timer = window.setInterval(() => setNow(Date.now()), 60_000);

            return () => window.clearInterval(timer);
          }, []);

          React.useEffect(() => () => releaseDrawer(), []);

          React.useEffect(() => {
            if (!menuOpen) return;

            const onPointerDown = (event: PointerEvent) => {
              const target = event.target;

              if (!(target instanceof Node)) return;
              if (menu.current?.contains(target) === true) return;
              if (trigger.current?.contains(target) === true) return;

              setMenuOpen(false);
            };

            const onKeyDown = (event: KeyboardEvent) => {
              if (event.key !== "Escape") return;

              event.preventDefault();
              event.stopPropagation();
              setMenuOpen(false);
              trigger.current?.querySelector("button")?.focus();
            };

            const onFocusIn = (event: FocusEvent) => {
              const target = event.target;

              if (!(target instanceof Node)) return;
              if (menu.current?.contains(target) === true) return;
              if (trigger.current?.contains(target) === true) return;

              setMenuOpen(false);
            };

            document.addEventListener("pointerdown", onPointerDown, true);
            document.addEventListener("keydown", onKeyDown, true);
            document.addEventListener("focusin", onFocusIn, true);

            return () => {
              document.removeEventListener("pointerdown", onPointerDown, true);
              document.removeEventListener("keydown", onKeyDown, true);
              document.removeEventListener("focusin", onFocusIn, true);
            };
          }, [menuOpen]);

          React.useEffect(() => {
            if (!menuOpen) return;

            const selected =
              menu.current?.querySelector<HTMLElement>('[aria-checked="true"]') ??
              menu.current?.querySelector<HTMLElement>('[role="menuitemradio"]');

            selected?.focus();
          }, [menuOpen]);

          const board = React.useMemo(
            () =>
              project === undefined
                ? []
                : buildBoard(
                    project,
                    sessions,
                    statuses,
                    workspaces.archivedSessionIds,
                    query,
                  ),
            [project, sessions, statuses, workspaces.archivedSessionIds, query],
          );

          const drawerTitle =
            drawer.sessionId === undefined
              ? ""
              : (sessions.byId[drawer.sessionId]?.displayTitle ?? "Thread");
          const drawerSubtitle = project?.title ?? "Project";

          function selectProject(workspaceId: string): void {
            releaseDrawer();
            setStored(workspaceId);
            storeProject(workspaceId);
            setQuery("");
            setNotice(null);
            setMenuOpen(false);
            trigger.current?.querySelector("button")?.focus();
          }

          function openInChat(): void {
            if (drawer.sessionId === undefined) return;

            ctx.uiWorkspace.openSession(drawer.sessionId);
          }

          function onMenuKeyDown(event: React.KeyboardEvent<HTMLDivElement>): void {
            const items = [
              ...(menu.current?.querySelectorAll<HTMLElement>('[role="menuitemradio"]') ?? []),
            ];

            if (items.length === 0) return;

            const index = items.indexOf(document.activeElement as HTMLElement);

            if (event.key === "ArrowDown") {
              event.preventDefault();
              items[(index + 1) % items.length]?.focus();
            } else if (event.key === "ArrowUp") {
              event.preventDefault();
              items[(index - 1 + items.length) % items.length]?.focus();
            } else if (event.key === "Home") {
              event.preventDefault();
              items[0]?.focus();
            } else if (event.key === "End") {
              event.preventDefault();
              items[items.length - 1]?.focus();
            }
          }

          function renderCard(card: BoardCard) {
            const title = card.session.displayTitle || "Untitled thread";
            const activity = threadActivity(card.session, card.status);
            const branch = recordedBranch(card.session);
            const folder = card.session.cwd?.split(/[/\\]/u).filter(Boolean).at(-1);
            const detail = branch ?? folder;
            const selected = drawer.sessionId === card.session.id;
            const updated = new Date(card.session.updatedAt);

            return (
              <SidebarThreadCard
                key={card.session.id}
                className="ak-card"
                isActive={selected}
                disabled={card.archived}
                aria-label={`${title}${card.archived ? " (archived)" : ""}`}
                title={title}
                workspace={project?.title ?? "Project"}
                badge={mark}
                activity={
                  activity === undefined ? (
                    <time dateTime={updated.toISOString()} title={updated.toLocaleString()}>
                      {threadAge(card.session.updatedAt, now)}
                    </time>
                  ) : (
                    <span className="dsh-core-ui-thread-status" data-tone={activity.tone}>
                      {activity.label}
                    </span>
                  )
                }
                detail={
                  detail === undefined ? undefined : (
                    <>
                      <Icon name={branch === undefined ? "folder" : "branch"} />
                      <span
                        className="dsh-core-ui-thread-text"
                        title={branch ?? card.session.cwd}
                      >
                        {detail}
                      </span>
                    </>
                  )
                }
                onClick={() => {
                  if (card.archived) return;
                  if (!openThread(card.session.id)) {
                    setNotice("Could not open this thread. Try again.");
                  } else {
                    setNotice(null);
                  }
                }}
              />
            );
          }

          return (
            <div
              className="ak-root"
              data-amirreza-kanban=""
              inert={drawer.reference !== undefined}
            >
              <header className="ak-toolbar">
                <div className="ak-project">
                  <span ref={trigger} className="ak-project-trigger-wrap">
                    <Button
                      size="xs"
                      className="ak-project-trigger"
                      aria-haspopup="menu"
                      aria-expanded={menuOpen}
                      onClick={() => setMenuOpen((open) => !open)}
                    >
                      <span
                        className="dsh-core-ui-thread-mark"
                        data-tone={mark.tone}
                        aria-hidden="true"
                      >
                        {project === undefined ? "–" : mark.initials}
                      </span>
                      <span className="ak-project-name">{project?.title ?? "Projects"}</span>
                      <Icon name="chevron" />
                    </Button>
                  </span>
                  {menuOpen && (
                    <div
                      ref={menu}
                      className="ak-project-menu"
                      role="menu"
                      aria-label="Switch project"
                      onKeyDown={onMenuKeyDown}
                      onBlur={(event) => {
                        const next = event.relatedTarget;

                        if (
                          next instanceof Node &&
                          (event.currentTarget.contains(next) ||
                            trigger.current?.contains(next) === true)
                        )
                          return;

                        setMenuOpen(false);
                      }}
                    >
                      {workspaces.items.length === 0 ? (
                        <p className="ak-project-menu-empty">No projects yet</p>
                      ) : (
                        workspaces.items.map((item) => {
                          const itemMark = workspaceMark(item.title);

                          return (
                            <button
                              key={item.workspaceId}
                              type="button"
                              role="menuitemradio"
                              aria-checked={item.workspaceId === projectId}
                              className="ak-project-option"
                              onClick={() => selectProject(item.workspaceId)}
                            >
                              <span
                                className="dsh-core-ui-thread-mark"
                                data-tone={itemMark.tone}
                                aria-hidden="true"
                              >
                                {itemMark.initials}
                              </span>
                              <span className="ak-project-option-name">{item.title}</span>
                              <span className="ak-project-check" aria-hidden="true">
                                {item.workspaceId === projectId ? <Icon name="check" /> : null}
                              </span>
                              <span className="ak-project-option-count">
                                {projectThreadCount(item, sessions)}
                              </span>
                            </button>
                          );
                        })
                      )}
                    </div>
                  )}
                </div>
                <div className="ak-toolbar-spacer" />
                <div className="ak-search">
                  <SearchInput
                    aria-label="Search threads"
                    placeholder="Search threads…"
                    value={query}
                    onChange={(event) => setQuery(event.currentTarget.value)}
                  />
                </div>
                <Button
                  size="xs"
                  className="ak-toolbar-button"
                  title="Show the standard chat view"
                  onClick={() => {
                    if (drawer.sessionId !== undefined) {
                      ctx.uiWorkspace.openSession(drawer.sessionId);
                      return;
                    }

                    ctx.layout.selectPanel(null);
                  }}
                >
                  <Icon name="chat" />
                  <span className="ak-toolbar-button-label">Chat view</span>
                </Button>
                <Button
                  size="xs"
                  className="ak-toolbar-button"
                  title="Show or hide navigation"
                  onClick={() => ctx.layout.toggleSidebar()}
                >
                  <Icon name="panel" />
                  <span className="ak-toolbar-button-label">Navigation</span>
                </Button>
              </header>

              {notice === null ? null : (
                <div className="ak-notice" role="alert">
                  <span>{notice}</span>
                  <Button size="xs" onClick={() => setNotice(null)}>
                    Dismiss
                  </Button>
                </div>
              )}

              {workspaces.state === "error" ? (
                <div className="ak-state" role="alert">
                  <strong>Projects unavailable</strong>
                  <span>
                    {workspaces.error?.message ??
                      "DSH could not load the workspace list. Reconnect and try again."}
                  </span>
                </div>
              ) : !ready ? (
                <div className="ak-state" role="status">
                  Loading board…
                </div>
              ) : project === undefined ? (
                <div className="ak-state" role="status">
                  <strong>No projects yet</strong>
                  <span>Open a folder in DSH to create a workspace, then come back.</span>
                </div>
              ) : query.trim() !== "" && board.every((column) => column.cards.length === 0) ? (
                <div className="ak-state" role="status">
                  <strong>No threads match “{query.trim()}”</strong>
                  <span>Try another title, project, or path.</span>
                  <Button size="xs" className="ak-toolbar-button" onClick={() => setQuery("")}>
                    Clear search
                  </Button>
                </div>
              ) : (
                <div className="ak-board" role="region" aria-label={`${project.title} board`}>
                  {board.map((column) => (
                    <section
                      key={column.id}
                      className="ak-column"
                      data-column={column.id}
                      aria-label={column.title}
                    >
                      <header className="ak-column-header">
                        <span className="ak-column-name">
                          <span
                            className="ak-column-dot"
                            data-column={column.id}
                            aria-hidden="true"
                          />
                          {column.title}
                        </span>
                        <span className="ak-column-count">{column.cards.length}</span>
                      </header>
                      <div className="ak-column-cards">
                        {column.cards.length === 0 ? (
                          <p className="ak-column-empty">
                            {query.trim() === "" ? column.empty : "No matches"}
                          </p>
                        ) : (
                          column.cards.map(renderCard)
                        )}
                      </div>
                    </section>
                  ))}
                </div>
              )}

              {drawer.reference !== undefined && drawer.sessionId !== undefined
                ? createPortal(
                    <DrawerHost
                      title={drawerTitle || "Thread"}
                      subtitle={drawerSubtitle}
                      running={drawerRunning}
                      openInChat={openInChat}
                      close={releaseDrawer}
                    >
                      <SessionProvider session={drawer.reference}>
                        {renderSlot("amirreza-kanban.drawer", {})}
                      </SessionProvider>
                    </DrawerHost>,
                    document.body,
                  )
                : null}
            </div>
          );
        }

        function BoardLauncher() {
          return (
            <Button
              size="xs"
              className="ak-board-launcher"
              aria-label="Open kanban board"
              title="Open kanban board"
              onClick={() => ctx.layout.selectPanel("kanban")}
            >
              <Icon name="board" />
              <span>Board</span>
            </Button>
          );
        }

        function BoardPanelIcon({ size }: { size: number }) {
          return <Icon name="board" size={size} />;
        }

        ctx.effect(() => {
          const style = document.createElement("style");

          style.dataset.dshKanban = "";
          style.textContent = css;
          document.head.append(style);

          return () => style.remove();
        }, "kanban: styles");

        ctx.effect(() => {
          const timer = window.setTimeout(() => {
            if (window.innerWidth < 1024) return;
            if (document.querySelector("[data-sidebar-collapsed]") !== null) return;

            ctx.layout.toggleSidebar();
          }, 0);

          return () => {
            window.clearTimeout(timer);
            releaseDrawer();
          };
        }, "kanban: main takeover");

        ctx.slots.inject("main", () => {
          const dispose = ctx.slots.register(
            {
              name: "main",
              key: "kanban",
              children: { "amirreza-kanban.drawer": { kind: "single", scope: "session" } },
            },
            KanbanBoard,
          );

          try {
            ctx.layout.selectPanel("kanban");
          } catch (error) {
            console.error("[amirreza-ui-kanban] could not select the board", error);
          }

          return dispose;
        });

        ctx.slots.inject("amirreza-kanban.drawer", () =>
          ctx.slots.register({ name: "amirreza-kanban.drawer" }, KanbanDrawer),
        );

        ctx.slots.inject("conversation.header.leading", () =>
          ctx.slots.register({ name: "conversation.header.leading" }, BoardLauncher),
        );

        ctx.slots.inject("sidebar.panellist", () =>
          ctx.slots.register(
            { name: "sidebar.panellist", id: "kanban", order: -10, label: "Board" },
            BoardPanelIcon,
          ),
        );
      },
    };
  },
});
