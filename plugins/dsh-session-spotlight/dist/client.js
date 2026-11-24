"use strict";
(() => {
  // src/sessions.ts
  function recentSessions(sessions, workspaces) {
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
      return [
        {
          id: id2,
          title: session.displayTitle,
          workspace: workspaceNames.get(id2) || session.cwd?.split(/[/\\]/).filter(Boolean).at(-1) || "",
          updatedAt: session.updatedAt,
          current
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
  var spotlight_default = '.dsh-spotlight-close {\n  display: inline-grid;\n  place-items: center;\n  flex: none;\n  width: 32px;\n  height: 32px;\n  padding: 0;\n  border: 0;\n  border-radius: 8px;\n  background: transparent;\n  color: var(--dsw-alias-label-secondary);\n  cursor: pointer;\n}\n.dsh-spotlight-close:hover {\n  background: var(--dsw-alias-interactive-bg-hover);\n}\n.dsh-spotlight-close:focus-visible {\n  outline: 2px solid var(--dsw-alias-state-business-primary);\n  outline-offset: -2px;\n}\n.dsh-spotlight {\n  box-sizing: border-box;\n  width: min(580px, calc(100% - 32px));\n  max-height: calc(100dvh - 32px);\n  margin: auto;\n  padding: 0;\n  border: 1px solid var(--dsw-alias-border-l4);\n  border-radius: 16px;\n  background: var(--dsw-alias-bg-base);\n  color: var(--dsw-alias-label-primary);\n  font: inherit;\n  pointer-events: auto;\n}\n.dsh-spotlight::backdrop {\n  background: var(--dsw-alias-bg-mask-1);\n}\n.dsh-spotlight-content {\n  display: flex;\n  flex-direction: column;\n  max-height: min(520px, calc(100dvh - 36px));\n}\n.dsh-spotlight-search {\n  display: flex;\n  align-items: center;\n  gap: 12px;\n  padding: 12px 14px 12px 18px;\n  border-bottom: 1px solid var(--dsw-alias-border-l4);\n  color: var(--dsw-alias-label-secondary);\n}\n.dsh-spotlight-search input {\n  flex: 1;\n  min-width: 0;\n  padding: 5px 0;\n  border: 0;\n  outline: none;\n  background: transparent;\n  color: var(--dsw-alias-label-primary);\n  font: inherit;\n  font-size: 17px;\n}\n.dsh-spotlight-search:has(input:focus-visible) {\n  box-shadow: inset 0 -2px var(--dsw-alias-state-business-primary);\n}\n.dsh-spotlight-search input::placeholder {\n  color: var(--dsw-alias-label-secondary);\n}\n.dsh-spotlight-close {\n  font-size: 21px;\n}\n.dsh-spotlight-results {\n  overflow: auto;\n  overscroll-behavior: contain;\n  min-height: 0;\n  margin: 0;\n  padding: 6px;\n  list-style: none;\n}\n.dsh-spotlight-results:empty {\n  padding: 0;\n}\n.dsh-spotlight-results li {\n  display: flex;\n  align-items: center;\n  justify-content: space-between;\n  gap: 12px;\n  min-height: 44px;\n  box-sizing: border-box;\n  padding: 5px 12px;\n  border-radius: 8px;\n  cursor: pointer;\n  font-size: 14px;\n}\n.dsh-spotlight-results li:hover,\n.dsh-spotlight-results li[aria-selected="true"] {\n  background: var(--dsw-alias-interactive-bg-hover);\n}\n.dsh-spotlight-results li[aria-selected="true"] {\n  box-shadow: inset 2px 0 var(--dsw-alias-state-business-primary);\n}\n.dsh-spotlight-labels {\n  min-width: 0;\n  display: grid;\n  gap: 2px;\n}\n.dsh-spotlight-labels > * {\n  overflow: hidden;\n  text-overflow: ellipsis;\n  white-space: nowrap;\n}\n.dsh-spotlight-results small,\n.dsh-spotlight-message,\n.dsh-spotlight-footer {\n  color: var(--dsw-alias-label-secondary);\n}\n.dsh-spotlight-message {\n  margin: 0;\n  padding: 15px 18px;\n  font-size: 14px;\n}\n.dsh-spotlight-footer {\n  display: flex;\n  flex-wrap: wrap;\n  gap: 8px 14px;\n  padding: 9px 18px;\n  border-top: 1px solid var(--dsw-alias-border-l4);\n  font-size: 12px;\n}\n.dsh-spotlight-footer kbd {\n  border: 1px solid var(--dsw-alias-border-l4);\n  border-radius: 4px;\n  padding: 0 4px;\n  font: inherit;\n}\n';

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
        inject: ["slots", "locale", "shortcuts", "uiSession", "uiWorkspace"],
        apply(ctx) {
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
          function Palette({ t: t2, useSessions, useWorkspaces }) {
            const sessions = useSessions((snapshot) => snapshot);
            const workspaces = useWorkspaces((snapshot) => snapshot);
            const ready = sessions.phase === "ready" && workspaces.phase === "ready";
            const all = useMemo(() => recentSessions(sessions, workspaces), [sessions, workspaces]);
            const [query, setQuery] = useState("");
            const [selectedId, setSelectedId] = useState();
            const [failed, setFailed] = useState(false);
            const rows = ready ? searchSessions(all, query) : [];
            const selected = rows.find((row) => row.id === selectedId) ?? rows[0];
            const dialog = useRef(null);
            const input = useRef(null);
            const activeOption = useRef(null);
            const listId = useId();
            const optionId = (sessionId) => `${listId}-${sessionId}`;
            useLayoutEffect(() => {
              const element = dialog.current;
              element?.showModal();
              input.current?.focus();
              return () => {
                element?.close();
              };
            }, []);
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
              "dialog",
              {
                ref: dialog,
                className: "dsh-spotlight",
                role: "dialog",
                "aria-modal": "true",
                "data-shortcut-modal": modalId,
                "data-dsh-animate-in": "dialog",
                "aria-label": t2("title"),
                onCancel: (event) => {
                  event.preventDefault();
                  close();
                },
                onClick: (event) => {
                  if (event.target === event.currentTarget) close();
                }
              },
              /* @__PURE__ */ React.createElement("div", { className: "dsh-spotlight-content" }, /* @__PURE__ */ React.createElement("div", { className: "dsh-spotlight-search" }, /* @__PURE__ */ React.createElement(SearchIcon, null), /* @__PURE__ */ React.createElement(
                "input",
                {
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
                "button",
                {
                  type: "button",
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
                rows.map((row) => /* @__PURE__ */ React.createElement(
                  "li",
                  {
                    key: row.id,
                    id: optionId(row.id),
                    role: "option",
                    "aria-selected": row === selected,
                    ref: row === selected ? activeOption : void 0,
                    onMouseDown: (event) => {
                      event.preventDefault();
                    },
                    onClick: () => {
                      select(row.id);
                    }
                  },
                  /* @__PURE__ */ React.createElement("span", { className: "dsh-spotlight-labels" }, /* @__PURE__ */ React.createElement("span", { title: row.title }, row.title), row.workspace && /* @__PURE__ */ React.createElement("small", { title: row.workspace }, row.workspace)),
                  row.current && /* @__PURE__ */ React.createElement("small", null, t2("current"))
                ))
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
