import type { KeyboardEvent } from "react";
import type { SessionList, SessionStatus, WorkspaceList } from "./sessions.ts";
import { recentSessions, searchSessions, threadAge } from "./sessions.ts";
import css from "./spotlight.css";

const id = "@local/dsh-session-spotlight";
const commandId = "session.spotlight";
const modalId = "session-spotlight";

const en = {
  title: "Switch session",
  search: "Search sessions or workspaces…",
  loading: "Loading sessions…",
  empty: "No sessions to switch to.",
  noMatches: "No matching sessions.",
  current: "Current",
  approval: "Approval",
  review: "Review",
  question: "Question",
  running: "Running",
  finished: "Finished",
  close: "Close",
  navigate: "Navigate",
  open: "Open",
  failed: "Couldn’t open this session. Try again.",
};

const zh = {
  title: "切换会话",
  search: "搜索会话或工作区…",
  loading: "正在加载会话…",
  empty: "没有可切换的会话。",
  noMatches: "没有匹配的会话。",
  current: "当前",
  approval: "待批准",
  review: "待审阅",
  question: "待回答",
  running: "运行中",
  finished: "已完成",
  close: "关闭",
  navigate: "选择",
  open: "打开",
  failed: "无法打开此会话，请重试。",
};

type Translate = (key: keyof typeof en) => string;

type Props = { t: Translate };

type SnapshotSelector<Snapshot> = <Selected>(select: (snapshot: Snapshot) => Selected) => Selected;

export type PaletteProps = Props & {
  useSessions: SnapshotSelector<SessionList>;
  useSessionStatus: SnapshotSelector<ReadonlyMap<string, SessionStatus>>;
  useWorkspaces: SnapshotSelector<WorkspaceList>;
};

window.__ModuleLoader__.load({
  id,
  factory(require) {
    const React = require("react");
    const { useId, useLayoutEffect, useMemo, useRef, useState, useSyncExternalStore } = React;

    function SearchIcon() {
      return (
        <svg
          width="18"
          height="18"
          viewBox="0 0 24 24"
          fill="none"
          stroke="currentColor"
          strokeWidth="1.8"
          strokeLinecap="round"
          aria-hidden="true"
        >
          <circle cx="10.5" cy="10.5" r="6" />
          <path d="m15 15 4.5 4.5" />
        </svg>
      );
    }

    return {
      inject: ["slots", "locale", "shortcuts", "uiSession", "uiWorkspace", "coreUi"],
      apply(ctx) {
        const { Button, Input, Dialog, SidebarThreadCard } = ctx.coreUi;
        let open = false;
        const listeners = new Set<() => void>();

        const subscribe = (listener: () => void) => {
          listeners.add(listener);

          return () => {
            listeners.delete(listener);
          };
        };

        const setOpen = (next: boolean) => {
          if (open === next) return;
          open = next;

          for (const listener of listeners) listener();
        };

        const getOpen = () => open;

        const close = () => {
          setOpen(false);
        };

        function Palette({ t, useSessions, useSessionStatus, useWorkspaces }: PaletteProps) {
          const sessions = useSessions((snapshot) => snapshot);
          const statuses = useSessionStatus((snapshot) => snapshot);
          const workspaces = useWorkspaces((snapshot) => snapshot);
          const ready = sessions.phase === "ready" && workspaces.phase === "ready";

          const all = useMemo(
            () => recentSessions(sessions, workspaces, statuses),
            [sessions, statuses, workspaces],
          );

          const [query, setQuery] = useState("");
          const [selectedId, setSelectedId] = useState<string>();
          const [failed, setFailed] = useState(false);
          const rows = ready ? searchSessions(all, query) : [];
          const selected = rows.find((row) => row.id === selectedId) ?? rows[0];
          const input = useRef<HTMLInputElement>(null);
          const activeOption = useRef<HTMLButtonElement>(null);
          const now = Date.now();
          const listId = useId();
          const optionId = (sessionId: string) => `${listId}-${sessionId}`;

          useLayoutEffect(() => {
            activeOption.current?.scrollIntoView({ block: "nearest" });
          }, [selected?.id, query]);

          function select(sessionId: string) {
            try {
              ctx.uiWorkspace.openSession(sessionId);
              close();
            } catch (error) {
              console.warn("Session Spotlight could not open session", error);
              setFailed(true);
            }
          }

          function onKeyDown(event: KeyboardEvent<HTMLInputElement>) {
            if (event.nativeEvent.isComposing || event.ctrlKey || event.metaKey || event.altKey)
              return;

            if (event.key === "Enter") {
              event.preventDefault();

              if (selected && !event.repeat) select(selected.id);

              return;
            }

            if (event.key !== "ArrowDown" && event.key !== "ArrowUp") return;
            event.preventDefault();

            if (!selected) return;
            const index = rows.indexOf(selected);
            const delta = event.key === "ArrowDown" ? 1 : -1;
            setSelectedId(rows[(index + delta + rows.length) % rows.length]?.id);
            setFailed(false);
          }

          return (
            <Dialog
              className="dsh-spotlight"
              initialFocusRef={input}
              data-shortcut-modal={modalId}
              aria-label={t("title")}
              onDismiss={close}
            >
              <div className="dsh-spotlight-content">
                <div className="dsh-spotlight-search">
                  <SearchIcon />
                  <Input
                    className="dsh-spotlight-input"
                    ref={input}
                    role="combobox"
                    aria-label={t("search")}
                    aria-autocomplete="list"
                    aria-expanded="true"
                    aria-controls={listId}
                    aria-activedescendant={selected ? optionId(selected.id) : undefined}
                    placeholder={t("search")}
                    autoComplete="off"
                    spellCheck={false}
                    value={query}
                    onKeyDown={onKeyDown}
                    onChange={(event) => {
                      setQuery(event.currentTarget.value);
                      setSelectedId(undefined);
                      setFailed(false);
                    }}
                  />
                  <Button
                    className="dsh-spotlight-close"
                    aria-label={t("close")}
                    title={t("close")}
                    onClick={close}
                  >
                    ×
                  </Button>
                </div>
                <ul
                  id={listId}
                  role="listbox"
                  aria-label={t("title")}
                  className="dsh-spotlight-results"
                >
                  {rows.map((row) => (
                    <li key={row.id} role="presentation">
                      <SidebarThreadCard
                        id={optionId(row.id)}
                        role="option"
                        aria-selected={row === selected}
                        aria-current={row.current ? "page" : undefined}
                        tabIndex={-1}
                        ref={row === selected ? activeOption : undefined}
                        isActive={row.current}
                        onMouseDown={(event) => {
                          event.preventDefault();
                        }}
                        onClick={() => {
                          select(row.id);
                        }}
                        title={row.title}
                        workspace={row.workspace}
                        badge={row.badge}
                        activity={
                          <>
                            {row.activity ? (
                              <span
                                className="dsh-core-ui-thread-status"
                                data-tone={row.activity.tone}
                              >
                                {t(row.activity.key)}
                              </span>
                            ) : (
                              <time
                                dateTime={new Date(row.updatedAt).toISOString()}
                                title={new Date(row.updatedAt).toLocaleString()}
                              >
                                {threadAge(row.updatedAt, now)}
                              </time>
                            )}
                            {row.current && (
                              <span className="dsh-spotlight-current">{t("current")}</span>
                            )}
                          </>
                        }
                      />
                    </li>
                  ))}
                </ul>
                {!rows.length && (
                  <p className="dsh-spotlight-message" role="status">
                    {t(!ready ? "loading" : query.trim() ? "noMatches" : "empty")}
                  </p>
                )}
                {failed && (
                  <p className="dsh-spotlight-message" role="alert">
                    {t("failed")}
                  </p>
                )}
                <footer className="dsh-spotlight-footer" aria-hidden="true">
                  <span>
                    <kbd>↑</kbd> <kbd>↓</kbd> {t("navigate")}
                  </span>
                  <span>
                    <kbd>↵</kbd> {t("open")}
                  </span>
                  <span>
                    <kbd>Esc</kbd> {t("close")}
                  </span>
                </footer>
              </div>
            </Dialog>
          );
        }

        function Overlay(props: PaletteProps) {
          const visible = useSyncExternalStore(subscribe, getOpen);

          return visible ? (
            <>
              <style>{css}</style>
              <Palette {...props} />
            </>
          ) : null;
        }

        ctx.effect(
          () => ctx.locale.register(modalId, { en, zh }),
          "session spotlight: translations",
        );
        const t = ctx.locale.bind(modalId);
        // Harness already owns Mod+K as a default. Its shortcut editor can set this command to Mod+K explicitly.
        ctx.effect(
          () =>
            ctx.shortcuts.register({
              id: commandId,
              label: () => t("title"),
              aliases: ["session spotlight"],
              defaults: {},
              regions: ["page", "editable"],
              modals: [modalId],
              resolve: ({ modal }) =>
                modal === null || modal === modalId
                  ? {
                      status: "handled",
                      run: () => {
                        setOpen(!getOpen());
                      },
                    }
                  : { status: "pass" },
            }),
          "session spotlight: keyboard command",
        );
        ctx.slots.inject("shell.overlay", () =>
          ctx.slots.register(
            {
              name: "shell.overlay",
              id: modalId,
              locale: modalId,
            },
            Overlay,
          ),
        );
      },
    };
  },
});
