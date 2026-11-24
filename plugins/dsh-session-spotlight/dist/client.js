"use strict";
(() => {
  // src/sessions.ts
  function threadActivity(session, status) {
    switch (status?.pendingInteraction?.kind) {
      case "approval":
        return { key: "approval", tone: "warning" };
      case "plan-review":
        return { key: "review", tone: "warning" };
      case "question":
        return { key: "question", tone: "warning" };
    }
    if (status?.running ?? session.running) return { key: "running", tone: "running" };
    if (status?.completionUnread) return { key: "finished", tone: "finished" };
    return void 0;
  }
  function threadAge(updatedAt, now) {
    const minutes = Math.floor((now - updatedAt) / 6e4);
    if (minutes < 1) return "Now";
    if (minutes < 60) return `${minutes}m`;
    if (minutes < 1440) return `${Math.floor(minutes / 60)}h`;
    return `${Math.floor(minutes / 1440)}d`;
  }
  function workspaceMark(title) {
    const words = title.match(/[\p{L}\p{N}]+/gu) ?? [];
    const initials = words.length > 1 ? words.slice(0, 2).map((word) => Array.from(word)[0]).join("") : Array.from(words[0] ?? "\u2013").slice(0, 2).join("");
    let tone = 0;
    for (const letter of title) tone = (tone * 31 + (letter.codePointAt(0) ?? 0)) % 4;
    return { initials: initials.toUpperCase(), tone };
  }
  function recentSessions(sessions, workspaces, statuses) {
    const archived = new Set(workspaces.archivedSessionIds);
    const workspaceNames = /* @__PURE__ */ new Map();
    for (const workspace of workspaces.items) {
      for (const id2 of workspace.sessionIds) workspaceNames.set(id2, workspace.title);
    }
    return sessions.ids.flatMap((id2) => {
      const session = sessions.byId[id2];
      if (!session || archived.has(id2) || session.origin === "subagent") return [];
      const current = (session.retainedBy.mainView ?? 0) > 0;
      if (session.blank && !current) return [];
      const workspace = workspaceNames.get(id2) || session.cwd?.split(/[/\\]/u).filter(Boolean).at(-1) || "";
      const activity = threadActivity(session, statuses.get(id2));
      return [
        {
          id: id2,
          title: session.displayTitle,
          workspace,
          updatedAt: session.updatedAt,
          current,
          badge: workspaceMark(workspace),
          activity
        }
      ];
    }).sort((a, b) => Number(a.current) - Number(b.current) || b.updatedAt - a.updatedAt);
  }
  function searchSessions(rows, query) {
    const terms = query.trim().toLowerCase().split(/\s+/u).filter(Boolean);
    if (!terms.length) return rows;
    return rows.filter((row) => {
      const text = `${row.title} ${row.workspace}`.toLowerCase();
      return terms.every((term) => text.includes(term));
    });
  }

  // src/spotlight.css
  var spotlight_default = '.dsh-spotlight {\n  width: min(580px, calc(100% - 32px));\n  max-height: calc(100dvh - 32px);\n}\n.dsh-spotlight-content {\n  display: flex;\n  flex-direction: column;\n  max-height: min(520px, calc(100dvh - 36px));\n}\n.dsh-spotlight-search {\n  display: flex;\n  align-items: center;\n  gap: 12px;\n  padding: 12px 14px 12px 18px;\n  border-bottom: 1px solid var(--dsw-alias-border-l4);\n  color: var(--dsw-alias-label-secondary);\n}\n.dsh-spotlight-search .dsh-spotlight-input {\n  flex: 1;\n  padding: 5px 0;\n  border: 0;\n  outline: none;\n  color: var(--dsw-alias-label-primary);\n  font-size: 17px;\n}\n.dsh-spotlight-search:has(.dsh-spotlight-input:focus-visible) {\n  box-shadow: inset 0 -2px var(--dsw-alias-state-business-primary);\n}\n.dsh-spotlight-search .dsh-spotlight-close {\n  color: var(--dsw-alias-label-secondary);\n  font-size: 21px;\n}\n.dsh-spotlight-results {\n  display: grid;\n  gap: 2px;\n  overflow: auto;\n  overscroll-behavior: contain;\n  min-height: 0;\n  margin: 0;\n  padding: 6px;\n  list-style: none;\n}\n.dsh-spotlight-results:empty {\n  padding: 0;\n}\n.dsh-spotlight-results li {\n  min-width: 0;\n}\n.dsh-spotlight-results .dsh-core-ui-thread-card {\n  box-sizing: border-box;\n  width: 100%;\n  cursor: pointer;\n}\n.dsh-spotlight-results .dsh-core-ui-thread-card[aria-selected="true"] {\n  background: var(--dsw-alias-interactive-bg-hover);\n  box-shadow: inset 2px 0 var(--dsw-alias-state-business-primary);\n}\n.dsh-spotlight-current {\n  border: 1px solid var(--dsw-alias-border-l4);\n  border-radius: 999px;\n  padding: 0 5px;\n  font-size: 10px;\n  line-height: 14px;\n  white-space: nowrap;\n}\n.dsh-spotlight-message,\n.dsh-spotlight-footer {\n  color: var(--dsw-alias-label-secondary);\n}\n.dsh-spotlight-message {\n  margin: 0;\n  padding: 15px 18px;\n  font-size: 14px;\n}\n.dsh-spotlight-footer {\n  display: flex;\n  flex-wrap: wrap;\n  gap: 8px 14px;\n  padding: 9px 18px;\n  border-top: 1px solid var(--dsw-alias-border-l4);\n  font-size: 12px;\n}\n.dsh-spotlight-footer kbd {\n  border: 1px solid var(--dsw-alias-border-l4);\n  border-radius: 4px;\n  padding: 0 4px;\n  font: inherit;\n}\n';

  // src/client.tsx
  var id = "@local/dsh-session-spotlight";
  var commandId = "session.spotlight";
  var modalId = "session-spotlight";
  var en = {
    title: "Switch session",
    search: "Search sessions or workspaces\u2026",
    loading: "Loading sessions\u2026",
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
    failed: "Couldn\u2019t open this session. Try again."
  };
  var zh = {
    title: "\u5207\u6362\u4F1A\u8BDD",
    search: "\u641C\u7D22\u4F1A\u8BDD\u6216\u5DE5\u4F5C\u533A\u2026",
    loading: "\u6B63\u5728\u52A0\u8F7D\u4F1A\u8BDD\u2026",
    empty: "\u6CA1\u6709\u53EF\u5207\u6362\u7684\u4F1A\u8BDD\u3002",
    noMatches: "\u6CA1\u6709\u5339\u914D\u7684\u4F1A\u8BDD\u3002",
    current: "\u5F53\u524D",
    approval: "\u5F85\u6279\u51C6",
    review: "\u5F85\u5BA1\u9605",
    question: "\u5F85\u56DE\u7B54",
    running: "\u8FD0\u884C\u4E2D",
    finished: "\u5DF2\u5B8C\u6210",
    close: "\u5173\u95ED",
    navigate: "\u9009\u62E9",
    open: "\u6253\u5F00",
    failed: "\u65E0\u6CD5\u6253\u5F00\u6B64\u4F1A\u8BDD\uFF0C\u8BF7\u91CD\u8BD5\u3002"
  };
  window.__ModuleLoader__.load({
    id,
    factory(require2) {
      const React = require2("react");
      const { useId, useLayoutEffect, useMemo, useRef, useState, useSyncExternalStore } = React;
      function SearchIcon() {
        return /* @__PURE__ */ React.createElement(
          "svg",
          {
            width: "18",
            height: "18",
            viewBox: "0 0 24 24",
            fill: "none",
            stroke: "currentColor",
            strokeWidth: "1.8",
            strokeLinecap: "round",
            "aria-hidden": "true"
          },
          /* @__PURE__ */ React.createElement("circle", { cx: "10.5", cy: "10.5", r: "6" }),
          /* @__PURE__ */ React.createElement("path", { d: "m15 15 4.5 4.5" })
        );
      }
      return {
        inject: ["slots", "locale", "shortcuts", "uiSession", "uiWorkspace", "coreUi"],
        apply(ctx) {
          const { Button, Input, Dialog, SidebarThreadCard } = ctx.coreUi;
          let open = false;
          const listeners = /* @__PURE__ */ new Set();
          const subscribe = (listener) => {
            listeners.add(listener);
            return () => {
              listeners.delete(listener);
            };
          };
          const setOpen = (next) => {
            if (open === next) return;
            open = next;
            for (const listener of listeners) listener();
          };
          const getOpen = () => open;
          const close = () => {
            setOpen(false);
          };
          function Palette({ t: t2, useSessions, useSessionStatus, useWorkspaces }) {
            const sessions = useSessions((snapshot) => snapshot);
            const statuses = useSessionStatus((snapshot) => snapshot);
            const workspaces = useWorkspaces((snapshot) => snapshot);
            const ready = sessions.phase === "ready" && workspaces.phase === "ready";
            const all = useMemo(
              () => recentSessions(sessions, workspaces, statuses),
              [sessions, statuses, workspaces]
            );
            const [query, setQuery] = useState("");
            const [selectedId, setSelectedId] = useState();
            const [failed, setFailed] = useState(false);
            const rows = ready ? searchSessions(all, query) : [];
            const selected = rows.find((row) => row.id === selectedId) ?? rows[0];
            const input = useRef(null);
            const activeOption = useRef(null);
            const now = Date.now();
            const listId = useId();
            const optionId = (sessionId) => `${listId}-${sessionId}`;
            useLayoutEffect(() => {
              activeOption.current?.scrollIntoView({ block: "nearest" });
            }, [selected?.id, query]);
            function select(sessionId) {
              try {
                ctx.uiWorkspace.openSession(sessionId);
                close();
              } catch (error) {
                console.warn("Session Spotlight could not open session", error);
                setFailed(true);
              }
            }
            function onKeyDown(event) {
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
            return /* @__PURE__ */ React.createElement(
              Dialog,
              {
                className: "dsh-spotlight",
                initialFocusRef: input,
                "data-shortcut-modal": modalId,
                "aria-label": t2("title"),
                onDismiss: close
              },
              /* @__PURE__ */ React.createElement("div", { className: "dsh-spotlight-content" }, /* @__PURE__ */ React.createElement("div", { className: "dsh-spotlight-search" }, /* @__PURE__ */ React.createElement(SearchIcon, null), /* @__PURE__ */ React.createElement(
                Input,
                {
                  className: "dsh-spotlight-input",
                  ref: input,
                  role: "combobox",
                  "aria-label": t2("search"),
                  "aria-autocomplete": "list",
                  "aria-expanded": "true",
                  "aria-controls": listId,
                  "aria-activedescendant": selected ? optionId(selected.id) : void 0,
                  placeholder: t2("search"),
                  autoComplete: "off",
                  spellCheck: false,
                  value: query,
                  onKeyDown,
                  onChange: (event) => {
                    setQuery(event.currentTarget.value);
                    setSelectedId(void 0);
                    setFailed(false);
                  }
                }
              ), /* @__PURE__ */ React.createElement(
                Button,
                {
                  className: "dsh-spotlight-close",
                  "aria-label": t2("close"),
                  title: t2("close"),
                  onClick: close
                },
                "\xD7"
              )), /* @__PURE__ */ React.createElement(
                "ul",
                {
                  id: listId,
                  role: "listbox",
                  "aria-label": t2("title"),
                  className: "dsh-spotlight-results"
                },
                rows.map((row) => /* @__PURE__ */ React.createElement("li", { key: row.id, role: "presentation" }, /* @__PURE__ */ React.createElement(
                  SidebarThreadCard,
                  {
                    id: optionId(row.id),
                    role: "option",
                    "aria-selected": row === selected,
                    "aria-current": row.current ? "page" : void 0,
                    tabIndex: -1,
                    ref: row === selected ? activeOption : void 0,
                    isActive: row.current,
                    onMouseDown: (event) => {
                      event.preventDefault();
                    },
                    onClick: () => {
                      select(row.id);
                    },
                    title: row.title,
                    workspace: row.workspace,
                    badge: row.badge,
                    activity: /* @__PURE__ */ React.createElement(React.Fragment, null, row.activity ? /* @__PURE__ */ React.createElement(
                      "span",
                      {
                        className: "dsh-core-ui-thread-status",
                        "data-tone": row.activity.tone
                      },
                      t2(row.activity.key)
                    ) : /* @__PURE__ */ React.createElement(
                      "time",
                      {
                        dateTime: new Date(row.updatedAt).toISOString(),
                        title: new Date(row.updatedAt).toLocaleString()
                      },
                      threadAge(row.updatedAt, now)
                    ), row.current && /* @__PURE__ */ React.createElement("span", { className: "dsh-spotlight-current" }, t2("current")))
                  }
                )))
              ), !rows.length && /* @__PURE__ */ React.createElement("p", { className: "dsh-spotlight-message", role: "status" }, t2(!ready ? "loading" : query.trim() ? "noMatches" : "empty")), failed && /* @__PURE__ */ React.createElement("p", { className: "dsh-spotlight-message", role: "alert" }, t2("failed")), /* @__PURE__ */ React.createElement("footer", { className: "dsh-spotlight-footer", "aria-hidden": "true" }, /* @__PURE__ */ React.createElement("span", null, /* @__PURE__ */ React.createElement("kbd", null, "\u2191"), " ", /* @__PURE__ */ React.createElement("kbd", null, "\u2193"), " ", t2("navigate")), /* @__PURE__ */ React.createElement("span", null, /* @__PURE__ */ React.createElement("kbd", null, "\u21B5"), " ", t2("open")), /* @__PURE__ */ React.createElement("span", null, /* @__PURE__ */ React.createElement("kbd", null, "Esc"), " ", t2("close"))))
            );
          }
          function Overlay(props) {
            const visible = useSyncExternalStore(subscribe, getOpen);
            return visible ? /* @__PURE__ */ React.createElement(React.Fragment, null, /* @__PURE__ */ React.createElement("style", null, spotlight_default), /* @__PURE__ */ React.createElement(Palette, { ...props })) : null;
          }
          ctx.effect(
            () => ctx.locale.register(modalId, { en, zh }),
            "session spotlight: translations"
          );
          const t = ctx.locale.bind(modalId);
          ctx.effect(
            () => ctx.shortcuts.register({
              id: commandId,
              label: () => t("title"),
              aliases: ["session spotlight"],
              defaults: {},
              regions: ["page", "editable"],
              modals: [modalId],
              resolve: ({ modal }) => modal === null || modal === modalId ? {
                status: "handled",
                run: () => {
                  setOpen(!getOpen());
                }
              } : { status: "pass" }
            }),
            "session spotlight: keyboard command"
          );
          ctx.slots.inject(
            "shell.overlay",
            () => ctx.slots.register(
              {
                name: "shell.overlay",
                id: modalId,
                locale: modalId
              },
              Overlay
            )
          );
        }
      };
    }
  });
})();
