import type { ComponentProps, ComponentType, HTMLAttributes, ReactNode } from "react";
import {
  applyColumnOrder,
  buildBoard,
  readStoredColumnOrder,
  recordedBranch,
  reorderColumn,
  storeColumnOrder,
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

type ViewTransitionDocument = Document & {
  startViewTransition?: (callback: () => void | Promise<void>) => {
    readonly ready: Promise<void>;
    readonly finished: Promise<void>;
  };
};

type BoardProps = {
  useSessions: Selector<SessionList>;
  useWorkspaces: Selector<WorkspaceList>;
  useSessionStatus: Selector<ReadonlyMap<string, SessionStatus>>;
  useContextMenu(): { getTriggerProps(target: SessionTarget): MenuTrigger };
};

type ClientContext = {
  effect(setup: () => Dispose, name: string): void;
  slots: {
    inject(slot: string, register: () => Dispose): Dispose;
    register<P>(
      options: {
        name: string;
        key?: string;
        priority?: number;
      },
      component: ComponentType<P>,
    ): Dispose;
  };
  layout: {
    toggleSidebar(): void;
    closeRightbar(): void;
    selectPanel(panelId: string | null): void;
  };
  uiWorkspace: {
    openSession(sessionId: string): void;
    startSession(): void;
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
  id: "@local/amirreza-ui-agent-kanban",
  factory(require) {
    const React = require("react");

    const icons = {
      board: "M3 3h4v14H3z M8 3h4v9H8z M13 3h4v11h-4z",
      branch:
        "M6 7v6m8-5v1a5 5 0 0 1-5 5H8 M6 7a2 2 0 1 0 0-4 2 2 0 0 0 0 4zm0 10a2 2 0 1 0 0-4 2 2 0 0 0 0 4zm8-9a2 2 0 1 0 0-4 2 2 0 0 0 0 4z",
      chat: "M3 4h14v9H8l-3 3v-3H3z",
      folder: "M2 6a1 1 0 0 1 1-1h5l2 2h7a1 1 0 0 1 1 1v7a1 1 0 0 1-1 1H3a1 1 0 0 1-1-1z",
      grip: "M8 6h.01 M8 10h.01 M8 14h.01 M12 6h.01 M12 10h.01 M12 14h.01",
      plus: "M10 4v12M4 10h12",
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
      inject: ["slots", "layout", "uiWorkspace", "coreUi"],
      apply(ctx) {
        const { Button, SearchInput, SidebarThreadCard } = ctx.coreUi;

        function transitionTo(update: () => void): void {
          const doc = document as ViewTransitionDocument;
          const reduced = window.matchMedia?.("(prefers-reduced-motion: reduce)").matches ?? false;

          if (reduced || typeof doc.startViewTransition !== "function") {
            update();
            return;
          }

          try {
            const transition = doc.startViewTransition(() => {
              update();

              // Let React commit the panel swap before the new snapshot is
              // taken. Waiting on rAF here stalls inside the transition; a
              // zero-delay task runs after the commit without tripping the
              // browser's DOM-update timeout.
              return new Promise<void>((resolve) => {
                window.setTimeout(resolve, 0);
              });
            });

            void transition.ready.catch(() => {});
            void transition.finished.catch(() => {});
          } catch {
            update();
          }
        }

        function HeaderBoardButton() {
          return (
            <Button
              className="ak-toolbar-button"
              size="xs"
              variant="ghost"
              title="Show agents board"
              aria-label="Show agents board"
              onClick={() => transitionTo(() => ctx.layout.selectPanel("agent-kanban"))}
            >
              <Icon name="board" />
              <span className="ak-toolbar-button-label">Board</span>
            </Button>
          );
        }

        function EmptySurface(): ReactNode {
          return null;
        }

        function AgentBoard({
          useSessions,
          useWorkspaces,
          useSessionStatus,
          useContextMenu,
        }: BoardProps) {
          const sessions = useSessions((value) => value);
          const workspaces = useWorkspaces((value) => value);
          const statuses = useSessionStatus((value) => value);
          const { getTriggerProps } = useContextMenu();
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

          React.useEffect(() => {
            const timer = window.setInterval(() => setNow(Date.now()), 60_000);

            return () => window.clearInterval(timer);
          }, []);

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

          function openThread(targetId: string): boolean {
            let failure: unknown;

            try {
              transitionTo(() => {
                try {
                  ctx.uiWorkspace.openSession(targetId);
                } catch (error) {
                  failure = error;
                  throw error;
                }
              });
            } catch (error) {
              failure = error;
            }

            if (failure !== undefined) {
              console.error("[amirreza-ui-agent-kanban] could not open the agent", failure);

              return false;
            }

            return true;
          }

          function startNewAgent(): void {
            transitionTo(() => {
              ctx.uiWorkspace.startSession();
              ctx.layout.selectPanel(null);
            });
          }

          function showChat(): void {
            transitionTo(() => ctx.layout.selectPanel(null));
          }

          function renderCard(card: BoardCard) {
            const title = card.session.displayTitle || "Untitled agent";
            const activity = threadActivity(card.session, card.status);
            const branch = recordedBranch(card.session);
            const folder = card.session.cwd?.split(/[/\\]/u).filter(Boolean).at(-1);
            const detail = branch ?? folder;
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
                aria-disabled={card.archived || undefined}
                aria-label={title + " in " + card.project + (card.archived ? " (archived)" : "")}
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
                    setNotice("Could not open this agent. Try again.");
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
              data-amirreza-agent-kanban=""
              data-ak-mode="board"
            >
              <div className="ak-main">
                <header className="ak-toolbar">
                <div className="ak-heading">
                  <span className="ak-heading-icon" aria-hidden="true">
                    <Icon name="board" size={18} />
                  </span>
                  <h1 className="ak-title">Agents</h1>
                  <span className="ak-title-count">{total}</span>
                </div>
                <div className="ak-toolbar-spacer" />
                <div className="ak-search">
                  <SearchInput
                    aria-label="Search agents"
                    placeholder="Search agents…"
                    value={query}
                    onChange={(event) => setQuery(event.currentTarget.value)}
                  />
                </div>
                <Button
                  size="xs"
                  className="ak-toolbar-button"
                  data-ak-new-agent=""
                  title="Start a new agent"
                  onClick={startNewAgent}
                >
                  <Icon name="plus" />
                  <span className="ak-toolbar-button-label">New agent</span>
                </Button>
                <Button
                  size="xs"
                  className="ak-toolbar-button"
                  title="Open the current conversation"
                  onClick={showChat}
                >
                  <Icon name="chat" />
                  <span className="ak-toolbar-button-label">Chat</span>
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
                  <strong>No agents yet</strong>
                  <span>Agents from every workspace appear here.</span>
                </div>
              ) : total === 0 ? (
                <div className="ak-state" role="status">
                  <strong>No agents match “{query.trim()}”</strong>
                  <span>Try another title, project, or path.</span>
                  <Button size="xs" className="ak-toolbar-button" onClick={() => setQuery("")}>
                    Clear search
                  </Button>
                </div>
              ) : (
                <div className="ak-board" role="region" aria-label="Agents board">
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
            </div>
          );
        }

        ctx.effect(() => {
          document.documentElement.setAttribute("data-amirreza-agent-kanban", "");

          const style = document.createElement("style");

          style.dataset.dshAgentKanban = "";
          style.textContent = css;
          document.head.append(style);

          return () => {
            style.remove();
            document.documentElement.removeAttribute("data-amirreza-agent-kanban");
          };
        }, "agent-kanban: styles");

        ctx.effect(() => {
          const timer = window.setTimeout(() => {
            if (document.querySelector("[data-sidebar-collapsed]") === null) {
              ctx.layout.toggleSidebar();
            }

            ctx.layout.closeRightbar();
          }, 0);

          return () => {
            window.clearTimeout(timer);
          };
        }, "agent-kanban: shell takeover");

        ctx.slots.inject("sidebar", () =>
          ctx.slots.register({ name: "sidebar", priority: -100 }, EmptySurface),
        );
        ctx.slots.inject("shell.leading", () =>
          ctx.slots.register({ name: "shell.leading", priority: -100 }, EmptySurface),
        );
        ctx.slots.inject("rightbar", () =>
          ctx.slots.register({ name: "rightbar", priority: -100 }, EmptySurface),
        );
        ctx.slots.inject("conversation.header.leading", () =>
          ctx.slots.register({ name: "conversation.header.leading" }, HeaderBoardButton),
        );
        ctx.slots.inject("main", () => {
          const dispose = ctx.slots.register(
            { name: "main", key: "agent-kanban" },
            AgentBoard,
          );

          try {
            ctx.layout.selectPanel("agent-kanban");
          } catch (error) {
            console.error("[amirreza-ui-agent-kanban] could not select the board", error);
          }

          return dispose;
        });
      },
    };
  },
});
