import type { ComponentProps, ComponentType, HTMLAttributes, ReactNode } from "react";
import {
  DRAWER_MIN_WIDTH,
  applyColumnOrder,
  buildBoard,
  clampDrawerWidth,
  drawerMaxWidth,
  projectTitleForSession,
  readStoredColumnOrder,
  readStoredDrawerWidth,
  recordedBranch,
  reorderColumn,
  storeColumnOrder,
  storeDrawerWidth,
  threadActivity,
  threadAge,
  workspaceMark,
  type BoardCard,
  type ColumnId,
  type SessionList,
  type SessionStatus,
  type WorkspaceList,
} from "./board.ts";
import css from "./kanban.css";

type Selector<Value> = <Selected>(select: (value: Value) => Selected) => Selected;

type Dispose = () => void;

type SessionTarget = {
  kind: "session";
  value: { sessionId: string; displayTitle: string };
};

type MenuTrigger = Pick<HTMLAttributes<HTMLElement>, "onContextMenu" | "onKeyDown" | "tabIndex">;

type SessionReference = {
  readonly sessionId: string;
  readonly ready: Promise<unknown>;
  release(): void;
};

type BoardMode = "board" | "chat";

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
  renderFactorySlot(
    name: string,
    owner: Record<string, unknown>,
    options?: { slots?: Record<string, ComponentType<any>> },
  ): ReactNode;
  SessionProvider: ComponentType<{ session: SessionReference; children?: ReactNode }>;
  sessionId: string | undefined;
  useSessions: Selector<SessionList>;
  useWorkspaces: Selector<WorkspaceList>;
  useSessionStatus: Selector<ReadonlyMap<string, SessionStatus>>;
  useContextMenu(): { getTriggerProps(target: SessionTarget): MenuTrigger };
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
    callback: (scope: {
      uiAnimations: { play(preset: string, element: HTMLElement): void };
      sidebarRight: { toggleExpanded(): void; isExpanded(): boolean };
    }) => void,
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
    toggleSidebar(): void;
  };
  sessions: {
    retain(sessionId: string, options: { source: string }): SessionReference;
    list: Observable<SessionList>;
  };
  uiWorkspace: {
    openSession(sessionId: string): void;
    startSession(workspaceId?: string): void;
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

    const icons = {
      board: "M3 3h4v14H3z M8 3h4v9H8z M13 3h4v11h-4z",
      branch:
        "M6 7v6m8-5v1a5 5 0 0 1-5 5H8 M6 7a2 2 0 1 0 0-4 2 2 0 0 0 0 4zm0 10a2 2 0 1 0 0-4 2 2 0 0 0 0 4zm8-9a2 2 0 1 0 0-4 2 2 0 0 0 0 4z",
      chat: "M3 4h14v9H8l-3 3v-3H3z",
      check: "m4 10 4 4 8-9",
      close: "M5 5l10 10M15 5L5 15",
      folder: "M2 6a1 1 0 0 1 1-1h5l2 2h7a1 1 0 0 1 1 1v7a1 1 0 0 1-1 1H3a1 1 0 0 1-1-1z",
      grip: "M8 6h.01 M8 10h.01 M8 14h.01 M12 6h.01 M12 10h.01 M12 14h.01",
      panel: "M3 4h14v12H3z M8 4v12",
      plus: "M10 4v12M4 10h12",
      rail: "M13 4h4v12h-4 M3 4h10v12H3z",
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
          playDrawer = (element) => scope.uiAnimations.play("drawer-left", element);
        });

        let toggleRightRail: (() => void) | undefined;

        ctx.inject(["sidebarRight"], (scope) => {
          toggleRightRail = () => scope.sidebarRight.toggleExpanded();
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

        let boardMode: BoardMode = "board";
        const modeListeners = new Set<() => void>();
        const modeSource: Observable<BoardMode> = {
          getSnapshot: () => boardMode,
          subscribe(listener) {
            modeListeners.add(listener);

            return () => {
              modeListeners.delete(listener);
            };
          },
        };

        function setBoardMode(next: BoardMode): void {
          if (boardMode === next) return;

          boardMode = next;

          for (const listener of modeListeners) listener();
        }

        let chatTargetId: string | undefined;
        const targetListeners = new Set<() => void>();
        const targetSource: Observable<string | undefined> = {
          getSnapshot: () => chatTargetId,
          subscribe(listener) {
            targetListeners.add(listener);

            return () => {
              targetListeners.delete(listener);
            };
          },
        };

        function setChatTarget(sessionId: string | undefined): void {
          if (chatTargetId === sessionId) return;

          chatTargetId = sessionId;

          for (const listener of targetListeners) listener();
        }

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

          ctx.uiWorkspace.openSession(sessionId);
          setChatTarget(sessionId);

          return true;
        }

        function openNewestBlankChat(): void {
          const state = ctx.sessions.list.getSnapshot();
          let newest: { id: string; updatedAt: number } | undefined;

          for (const id of state.ids) {
            const session = state.byId[id];

            if (session === undefined || !session.blank || session.origin === "subagent") continue;

            if (newest === undefined || session.updatedAt > newest.updatedAt) {
              newest = { id, updatedAt: session.updatedAt };
            }
          }

          if (newest === undefined) return;

          setChatTarget(newest.id);
          releaseDrawer();
          setBoardMode("chat");
          ctx.uiWorkspace.openSession(newest.id);
        }

        function scheduleNewChat(): void {
          window.setTimeout(openNewestBlankChat, 350);
        }

        function startNewThread(): void {
          ctx.uiWorkspace.startSession();
          scheduleNewChat();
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
          close,
          children,
        }: {
          title: string;
          subtitle: string;
          running: boolean;
          close: () => void;
          children: ReactNode;
        }) {
          const drawer = React.useRef<HTMLDivElement>(null);
          const runningRef = React.useRef(running);
          const [width, setWidth] = React.useState(() => readStoredDrawerWidth(window.innerWidth));
          const widthRef = React.useRef(width);
          const resizing = React.useRef(false);
          const [resizingNow, setResizingNow] = React.useState(false);

          runningRef.current = running;
          widthRef.current = width;

          function boardWidth(): number {
            return drawer.current?.parentElement?.clientWidth ?? window.innerWidth;
          }

          React.useEffect(() => {
            const onWindowResize = () => {
              setWidth((current) => clampDrawerWidth(current, boardWidth()));
            };

            window.addEventListener("resize", onWindowResize);

            return () => window.removeEventListener("resize", onWindowResize);
          }, []);

          React.useLayoutEffect(() => {
            const element = drawer.current;

            if (element === null) return;

            element.focus({ preventScroll: true });
            playDrawer?.(element);

            const onKeyDown = (event: KeyboardEvent) => {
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

            const onPointerDown = (event: PointerEvent) => {
              const target = event.target;

              if (!(target instanceof Node) || element.contains(target)) return;
              if (
                target instanceof Element &&
                target.closest('dialog[open], [role="menu"], [role="listbox"], [popover]') !== null
              ) {
                return;
              }

              close();
            };

            document.addEventListener("keydown", onKeyDown);
            document.addEventListener("pointerdown", onPointerDown, true);

            return () => {
              document.removeEventListener("keydown", onKeyDown);
              document.removeEventListener("pointerdown", onPointerDown, true);
            };
          }, [close]);

          function resizeTo(clientX: number): void {
            const root = drawer.current?.parentElement;
            const left = root?.getBoundingClientRect().left ?? 0;

            setWidth(clampDrawerWidth(clientX - left, boardWidth()));
          }

          function beginResize(event: React.PointerEvent<HTMLDivElement>): void {
            if (event.button !== 0) return;

            event.preventDefault();
            resizing.current = true;
            setResizingNow(true);
            event.currentTarget.setPointerCapture(event.pointerId);
          }

          function moveResize(event: React.PointerEvent<HTMLDivElement>): void {
            if (!resizing.current) return;

            resizeTo(event.clientX);
          }

          function endResize(event: React.PointerEvent<HTMLDivElement>): void {
            if (!resizing.current) return;

            resizing.current = false;
            setResizingNow(false);

            if (event.currentTarget.hasPointerCapture(event.pointerId)) {
              event.currentTarget.releasePointerCapture(event.pointerId);
            }

            storeDrawerWidth(widthRef.current);
          }

          function keyResize(event: React.KeyboardEvent<HTMLDivElement>): void {
            let next: number | undefined;

            if (event.key === "ArrowRight") next = widthRef.current + 24;
            else if (event.key === "ArrowLeft") next = widthRef.current - 24;
            else if (event.key === "Home") next = DRAWER_MIN_WIDTH;
            else if (event.key === "End") next = drawerMaxWidth(boardWidth());

            if (next === undefined) return;

            event.preventDefault();

            const clamped = clampDrawerWidth(next, boardWidth());

            setWidth(clamped);
            storeDrawerWidth(clamped);
          }

          return (
            <div
              ref={drawer}
              className="ak-drawer"
              data-resizing={resizingNow || undefined}
              style={{ width }}
              role="dialog"
              aria-modal="false"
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
                      aria-label="Close thread"
                      title="Close"
                      onClick={close}
                    >
                      <Icon name="close" />
                    </Button>
                  </div>
                </header>
                {children}
                <div
                  className="ak-drawer-resize"
                  role="separator"
                  aria-orientation="vertical"
                  aria-label="Resize thread drawer"
                  aria-valuemin={DRAWER_MIN_WIDTH}
                  aria-valuemax={Math.round(drawerMaxWidth(boardWidth()))}
                  aria-valuenow={Math.round(width)}
                  tabIndex={0}
                  onPointerDown={beginResize}
                  onPointerMove={moveResize}
                  onPointerUp={endResize}
                  onPointerCancel={endResize}
                  onLostPointerCapture={endResize}
                  onKeyDown={keyResize}
                />
            </div>
          );
        }

        function KanbanBoard({
          renderSlot,
          renderFactorySlot,
          SessionProvider,
          sessionId,
          useSessions,
          useWorkspaces,
          useSessionStatus,
          useContextMenu,
        }: BoardProps) {
          const sessions = useSessions((value) => value);
          const workspaces = useWorkspaces((value) => value);
          const statuses = useSessionStatus((value) => value);
          const { getTriggerProps } = useContextMenu();
          const mode = React.useSyncExternalStore(
            modeSource.subscribe,
            modeSource.getSnapshot,
          );
          const drawer = React.useSyncExternalStore(
            drawerSource.subscribe,
            drawerSource.getSnapshot,
          );
          const chatTarget = React.useSyncExternalStore(
            targetSource.subscribe,
            targetSource.getSnapshot,
          );
          const [chatReference, setChatReference] = React.useState<SessionReference | undefined>(
            undefined,
          );
          const [columnOrder, setColumnOrder] = React.useState<ColumnId[]>(readStoredColumnOrder);
          const [query, setQuery] = React.useState("");
          const [notice, setNotice] = React.useState<string | null>(null);
          const [now, setNow] = React.useState(() => Date.now());
          const [dragging, setDragging] = React.useState<ColumnId | null>(null);
          const draggingRef = React.useRef<ColumnId | null>(null);
          const [dropTarget, setDropTarget] = React.useState<ColumnId | null>(null);

          const board = React.useMemo(
            () => buildBoard(workspaces, sessions, statuses, query),
            [workspaces, sessions, statuses, query],
          );
          const ordered = React.useMemo(
            () => applyColumnOrder(board, columnOrder),
            [board, columnOrder],
          );
          const total = board.reduce((sum, column) => sum + column.cards.length, 0);
          const ready =
            sessions.phase === "ready" &&
            (workspaces.phase === "ready" || workspaces.state === "error");
          const chatSessionId = chatTarget ?? sessionId;
          const chatSummary =
            chatSessionId === undefined ? undefined : sessions.byId[chatSessionId];
          const chatHero = chatSummary === undefined || chatSummary.blank === true;
          const chatPhase = chatHero ? "hero" : "active";
          const chatTitle = chatSummary?.displayTitle ?? "New thread";
          const chatSubtitle =
            chatSessionId === undefined
              ? "Conversation"
              : projectTitleForSession(workspaces, sessions, chatSessionId);
          const drawerRunning =
            drawer.sessionId === undefined
              ? false
              : (statuses.get(drawer.sessionId)?.running ?? false);

          React.useEffect(() => {
            if (mode !== "chat" || chatSessionId === undefined) {
              setChatReference(undefined);
              return;
            }

            let reference: SessionReference;

            try {
              reference = ctx.sessions.retain(chatSessionId, { source: "kanban-chat" });
            } catch {
              setChatReference(undefined);
              return;
            }

            setChatReference(reference);

            return () => {
              reference.release();
              setChatReference(undefined);
            };
          }, [mode, chatSessionId]);

          React.useEffect(() => {
            const timer = window.setInterval(() => setNow(Date.now()), 60_000);

            return () => window.clearInterval(timer);
          }, []);

          const drawerTitle =
            drawer.sessionId === undefined
              ? ""
              : (sessions.byId[drawer.sessionId]?.displayTitle ?? "Thread");
          const drawerSubtitle =
            drawer.sessionId === undefined
              ? "Thread"
              : projectTitleForSession(workspaces, sessions, drawer.sessionId);

          function moveColumn(source: ColumnId, target: ColumnId): void {
            const next = reorderColumn(columnOrder, source, target);

            if (next.every((id, index) => id === columnOrder[index])) return;

            setColumnOrder(next);
            storeColumnOrder(next);
          }

          function moveColumnBy(id: ColumnId, delta: number): void {
            const index = columnOrder.indexOf(id);
            const target = columnOrder[index + delta];

            if (target !== undefined) moveColumn(id, target);
          }

          function beginColumnDrag(event: React.DragEvent<HTMLElement>, id: ColumnId): void {
            draggingRef.current = id;
            setDragging(id);
            setDropTarget(null);
            event.dataTransfer.effectAllowed = "move";
            event.dataTransfer.setData("text/plain", id);
          }

          function endColumnDrag(): void {
            draggingRef.current = null;
            setDragging(null);
            setDropTarget(null);
          }

          function dragOverColumn(event: React.DragEvent<HTMLElement>, id: ColumnId): void {
            if (draggingRef.current === null) return;

            if (draggingRef.current === id) {
              setDropTarget(null);

              return;
            }

            event.preventDefault();
            event.dataTransfer.dropEffect = "move";
            setDropTarget(id);
          }

          function dropColumn(event: React.DragEvent<HTMLElement>, id: ColumnId): void {
            event.preventDefault();

            const raw = event.dataTransfer.getData("text/plain");
            const source =
              draggingRef.current ?? columnOrder.find((candidate) => candidate === raw) ?? null;

            endColumnDrag();

            if (source !== null && source !== id) moveColumn(source, id);
          }

          function showChat(): void {
            const target = drawer.sessionId ?? sessionId;

            if (target !== undefined) setChatTarget(target);

            releaseDrawer();
            setBoardMode("chat");
          }

          function showBoard(): void {
            setBoardMode("board");
          }

          function renderCard(card: BoardCard) {
            const title = card.session.displayTitle || "Untitled thread";
            const activity = threadActivity(card.session, card.status);
            const branch = recordedBranch(card.session);
            const folder = card.session.cwd?.split(/[/\\]/u).filter(Boolean).at(-1);
            const detail = branch ?? folder;
            const selected = drawer.sessionId === card.session.id;
            const updated = new Date(card.session.updatedAt);
            const mark = workspaceMark(card.project);
            const target: SessionTarget = {
              kind: "session",
              value: { sessionId: card.session.id, displayTitle: title },
            };

            return (
              <SidebarThreadCard
                {...getTriggerProps(target)}
                key={card.session.id}
                className="ak-card"
                isActive={selected}
                aria-disabled={card.archived || undefined}
                aria-label={`${title} in ${card.project}${card.archived ? " (archived)" : ""}`}
                title={title}
                workspace={card.project}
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

          if (mode === "chat") {
            return (
              <div
                className="ak-root"
                data-ak-mode="chat"
                data-ak-session={chatSessionId ?? "none"}
              >
                <div className="ak-chat">
                  <header className="ak-chat-header">
                    <div className="ak-chat-heading">
                      <span className="ak-chat-eyebrow">{chatSubtitle}</span>
                      <h1 className="ak-chat-title">{chatTitle}</h1>
                    </div>
                    <div className="ak-chat-actions">
                      <Button
                        size="xs"
                        className="ak-toolbar-button"
                        title="Show the board"
                        onClick={showBoard}
                      >
                        <Icon name="board" />
                        <span className="ak-toolbar-button-label">Board</span>
                      </Button>
                      {chatSessionId === undefined || toggleRightRail === undefined ? null : (
                        <Button
                          size="xs"
                          className="ak-toolbar-button"
                          title="Show or hide the right rail"
                          onClick={() => toggleRightRail?.()}
                        >
                          <Icon name="rail" />
                          <span className="ak-toolbar-button-label">Right rail</span>
                        </Button>
                      )}
                    </div>
                  </header>
                  <div className="ak-chat-body">
                    {chatReference === undefined ? (
                      <div className="ak-state" role="status">
                        Loading conversation…
                      </div>
                    ) : (
                      <SessionProvider session={chatReference}>
                        {renderFactorySlot(
                          "conversation.content",
                          { variant: "main", phase: chatPhase, hero: chatHero },
                          { slots: { views: FixedChatView } },
                        )}
                      </SessionProvider>
                    )}
                  </div>
                </div>
              </div>
            );
          }

          return (
            <div
              className="ak-root"
              data-amirreza-kanban=""
              data-ak-mode="board"
              data-ak-session={chatTarget ?? sessionId ?? "none"}
            >
              <div className="ak-main">
                <header className="ak-toolbar">
                <div className="ak-heading">
                  <span className="ak-heading-icon" aria-hidden="true">
                    <Icon name="board" size={18} />
                  </span>
                  <h1 className="ak-title">All threads</h1>
                  <span className="ak-title-count">{total}</span>
                </div>
                <div className="ak-toolbar-spacer" />
                <div className="ak-search">
                  <SearchInput
                    aria-label="Search all threads"
                    placeholder="Search all threads…"
                    value={query}
                    onChange={(event) => setQuery(event.currentTarget.value)}
                  />
                </div>
                <Button
                  size="xs"
                  className="ak-toolbar-button"
                  data-ak-new-thread=""
                  title="Start a new thread"
                  onClick={startNewThread}
                >
                  <Icon name="plus" />
                  <span className="ak-toolbar-button-label">New thread</span>
                </Button>
                <Button
                  size="xs"
                  className="ak-toolbar-button"
                  title="Show the standard chat view"
                  onClick={showChat}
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
                {(chatTarget ?? sessionId) === undefined || toggleRightRail === undefined ? null : (
                  <Button
                    size="xs"
                    className="ak-toolbar-button"
                    title="Show or hide the right rail"
                    onClick={() => toggleRightRail?.()}
                  >
                    <Icon name="rail" />
                    <span className="ak-toolbar-button-label">Right rail</span>
                  </Button>
                )}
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
                <div className="ak-notice" role="alert">
                  <span>
                    {workspaces.error?.message ??
                      "Project names are unavailable; showing folder names instead."}
                  </span>
                </div>
              ) : null}

              {!ready ? (
                <div className="ak-state" role="status">
                  Loading board…
                </div>
              ) : total === 0 && query.trim() === "" ? (
                <div className="ak-state" role="status">
                  <strong>No threads yet</strong>
                  <span>Threads from every workspace appear here.</span>
                </div>
              ) : total === 0 ? (
                <div className="ak-state" role="status">
                  <strong>No threads match “{query.trim()}”</strong>
                  <span>Try another title, project, or path.</span>
                  <Button size="xs" className="ak-toolbar-button" onClick={() => setQuery("")}>
                    Clear search
                  </Button>
                </div>
              ) : (
                <div className="ak-board" role="region" aria-label="All threads board">
                  {ordered.map((column) => (
                    <section
                      key={column.id}
                      className="ak-column"
                      data-column={column.id}
                      data-dragging={dragging === column.id || undefined}
                      data-drop-target={dropTarget === column.id || undefined}
                      aria-label={column.title}
                      onDragOver={(event) => dragOverColumn(event, column.id)}
                      onDragLeave={(event) => {
                        const next = event.relatedTarget;

                        if (next instanceof Node && event.currentTarget.contains(next)) return;

                        setDropTarget((current) => (current === column.id ? null : current));
                      }}
                      onDrop={(event) => dropColumn(event, column.id)}
                    >
                      <header
                        className="ak-column-header"
                        draggable
                        tabIndex={0}
                        title="Drag to reorder; use the arrow keys when focused"
                        aria-keyshortcuts="ArrowLeft ArrowRight"
                        onDragStart={(event) => beginColumnDrag(event, column.id)}
                        onDragEnd={endColumnDrag}
                        onKeyDown={(event) => {
                          if (event.key === "ArrowLeft") {
                            event.preventDefault();
                            moveColumnBy(column.id, -1);
                          } else if (event.key === "ArrowRight") {
                            event.preventDefault();
                            moveColumnBy(column.id, 1);
                          }
                        }}
                      >
                        <span className="ak-column-grip" aria-hidden="true">
                          <Icon name="grip" size={14} />
                        </span>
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
                          <p className="ak-column-empty">{column.empty}</p>
                        ) : (
                          column.cards.map(renderCard)
                        )}
                      </div>
                    </section>
                  ))}
                </div>
              )}

              </div>

              {drawer.reference !== undefined && drawer.sessionId !== undefined ? (
                <DrawerHost
                  title={drawerTitle || "Thread"}
                  subtitle={drawerSubtitle}
                  running={drawerRunning}
                  close={releaseDrawer}
                >
                  <SessionProvider session={drawer.reference}>
                    {renderSlot("amirreza-kanban.drawer", {})}
                  </SessionProvider>
                </DrawerHost>
              ) : null}
            </div>
          );
        }

        ctx.effect(() => {
          const onClick = (event: MouseEvent) => {
            const target = event.target;

            if (!(target instanceof Element)) return;

            const button = target.closest("button, [role='button']");

            if (!(button instanceof HTMLElement)) return;
            if (button.hasAttribute("data-ak-new-thread")) return;

            const label = `${button.getAttribute("aria-label") ?? ""} ${button.textContent ?? ""}`.toLowerCase();

            if (!label.includes("new session") && !label.includes("new thread")) return;

            scheduleNewChat();
          };

          const onKeyDown = (event: KeyboardEvent) => {
            if (event.repeat || !event.altKey || !(event.metaKey || event.ctrlKey)) return;
            if (event.code !== "KeyN") return;

            scheduleNewChat();
          };

          document.addEventListener("click", onClick, true);
          document.addEventListener("keydown", onKeyDown, true);

          return () => {
            document.removeEventListener("click", onClick, true);
            document.removeEventListener("keydown", onKeyDown, true);
          };
        }, "kanban: new session actions");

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

        ctx.slots.inject("main.conversation", () =>
          ctx.slots.register(
            {
              name: "main.conversation",
              priority: -1,
              children: { "amirreza-kanban.drawer": { kind: "single", scope: "session" } },
            },
            KanbanBoard,
          ),
        );

        ctx.slots.inject("amirreza-kanban.drawer", () =>
          ctx.slots.register({ name: "amirreza-kanban.drawer" }, KanbanDrawer),
        );
      },
    };
  },
});
