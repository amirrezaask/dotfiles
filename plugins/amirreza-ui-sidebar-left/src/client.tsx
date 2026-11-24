import type { ComponentProps, ComponentType, ReactNode } from "react";
import { groupThreads, type SessionList, type WorkspaceList } from "./threads.ts";
import css from "./sidebar.css";

type Selector<Value> = <Selected>(select: (value: Value) => Selected) => Selected;

type SidebarProps = {
  wide: boolean;
  expandSidebar(): void;
  useSessions: Selector<SessionList>;
  useWorkspaces: Selector<WorkspaceList>;
  usePanelInfo: Selector<{ activePanelId: string | null }>;
};

type Dispose = () => void;

type ClientContext = {
  coreUi: {
    Button: ComponentType<ComponentProps<"button">>;
    Input: ComponentType<ComponentProps<"input">>;
    SidebarMenuButton: ComponentType<ComponentProps<"button"> & { isActive?: boolean }>;
    SidebarGroup: ComponentType<ComponentProps<"details"> & { label: ReactNode }>;
  };
  slots: {
    inject(slot: string, register: () => Dispose): Dispose;
    register<P>(
      options: { name: string; id: string; priority?: number },
      component: ComponentType<P>,
    ): Dispose;
  };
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
      search: "M8.5 14a5.5 5.5 0 1 0 0-11 5.5 5.5 0 0 0 0 11z M13 13l4 4",
      thread: "M4 4h12a1 1 0 0 1 1 1v8a1 1 0 0 1-1 1H9l-4 3v-3H4a1 1 0 0 1-1-1V5a1 1 0 0 1 1-1z",
      swap: "M4 7h12l-3-3 M16 13H4l3 3",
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
      inject: ["slots", "uiWorkspace", "coreUi"],
      apply(ctx) {
        const { Button, Input, SidebarMenuButton, SidebarGroup } = ctx.coreUi;

        function Threads({
          wide,
          expandSidebar,
          useSessions,
          useWorkspaces,
          usePanelInfo,
        }: SidebarProps) {
          const sessions = useSessions((snapshot) => snapshot);
          const workspaces = useWorkspaces((snapshot) => snapshot);
          const panel = usePanelInfo((info) => info.activePanelId);
          const [query, setQuery] = React.useState("");
          const ready = sessions.phase === "ready" && workspaces.phase === "ready";

          const groups = React.useMemo(
            () => groupThreads(workspaces, sessions, query),
            [workspaces, sessions, query],
          );

          const filtering = query.trim().length > 0;
          const count = groups.reduce((sum, group) => sum + group.sessions.length, 0);

          if (!wide) {
            return (
              <div className="dsh-threads-rail">
                <style>{css}</style>
                <Button aria-label="Open threads" title="Open threads" onClick={expandSidebar}>
                  <Icon name="panel" />
                </Button>
              </div>
            );
          }

          return (
            <nav className="dsh-threads" aria-label="Threads">
              <style>{css}</style>
              <header className="dsh-threads-header">
                <div className="dsh-threads-identity">
                  <span className="dsh-threads-mark">
                    <Icon name="panel" />
                  </span>
                  <strong>Threads</strong>
                </div>
                <div className="dsh-threads-search">
                  <Icon name="search" />
                  <Input
                    type="search"
                    aria-label="Search threads"
                    placeholder="Search threads…"
                    value={query}
                    onChange={(event) => setQuery(event.currentTarget.value)}
                  />
                </div>
              </header>
              <div className="dsh-threads-body">
                <h2 className="dsh-threads-section">
                  {filtering ? "Search results" : "Projects"}
                  <span>{ready ? groups.length : "–"}</span>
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
                      : "Start a thread to see it here."}
                  </div>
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
                          <span className="dsh-threads-name" title={group.path ?? group.title}>
                            {group.title}
                          </span>
                          <span className="dsh-threads-count">{group.sessions.length}</span>
                        </>
                      }
                    >
                      <ul className="dsh-threads-list">
                        {group.sessions.map((session) => {
                          const active = panel === null && Boolean(session.retainedBy.mainView);
                          const label = session.displayTitle || "New thread";

                          return (
                            <li key={session.id}>
                              <SidebarMenuButton
                                className="dsh-threads-row"
                                isActive={active}
                                aria-current={active ? "page" : undefined}
                                title={label}
                                onClick={() => ctx.uiWorkspace.openSession(session.id)}
                              >
                                <Icon name="thread" />
                                <span className="dsh-threads-name">{label}</span>
                              </SidebarMenuButton>
                            </li>
                          );
                        })}
                      </ul>
                    </SidebarGroup>
                  ))
                )}
              </div>
              <footer className="dsh-threads-footer">
                {ready && `${count} ${count === 1 ? "thread" : "threads"}`}
              </footer>
            </nav>
          );
        }

        let native = false;
        let registerThreads: (() => Dispose) | undefined;
        let unregisterThreads: Dispose | undefined;
        const listeners = new Set<() => void>();
        const useNative = () => native;

        function subscribe(listener: () => void) {
          listeners.add(listener);

          return () => {
            listeners.delete(listener);
          };
        }

        function SidebarMode() {
          const stock = React.useSyncExternalStore(subscribe, useNative);
          const label = stock ? "Show Threads sidebar" : "Show native workspace browser";

          return (
            <Button
              aria-label={label}
              title={label}
              onClick={() => {
                native = !native;

                if (native) {
                  unregisterThreads?.();
                  unregisterThreads = undefined;
                } else {
                  unregisterThreads = registerThreads?.();
                }

                for (const listener of listeners) listener();
              }}
            >
              <Icon name="swap" />
            </Button>
          );
        }

        ctx.slots.inject("sidebar.workspaces", () => {
          registerThreads = () =>
            ctx.slots.register(
              {
                name: "sidebar.workspaces",
                id: "amirreza-ui-sidebar-left",
                priority: -1,
              },
              Threads,
            );

          if (!native) unregisterThreads = registerThreads();

          return () => {
            unregisterThreads?.();
            unregisterThreads = undefined;
            registerThreads = undefined;
          };
        });
        ctx.slots.inject("sidebar.footer.action", () =>
          ctx.slots.register(
            {
              name: "sidebar.footer.action",
              id: "amirreza-ui-sidebar-left.mode",
            },
            SidebarMode,
          ),
        );
      },
    };
  },
});
