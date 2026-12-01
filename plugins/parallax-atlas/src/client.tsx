import type { ComponentType, ReactNode } from "react";
import css from "./atlas.css";
import plate from "./plate.svg";

type Session = {
  id: string;
  displayTitle: string;
  cwd?: string;
  origin?: string;
  blank: boolean;
  retainedBy: { mainView?: number };
  updatedAt: number;
};
type Selector<T> = <R>(select: (snapshot: T) => R) => R;
type Props = {
  useSessions: Selector<{
    phase: string;
    ids: readonly string[];
    byId: Record<string, Session | undefined>;
  }>;
  useWorkspaces: Selector<{
    phase: string;
    archivedSessionIds: readonly string[];
    items: readonly { title: string; sessionIds: readonly string[] }[];
  }>;
  useRemoteAccess(action: "session/create"): boolean;
};
type Dispose = () => void;
type Context = {
  slots: {
    inject(name: string, register: () => Dispose): Dispose;
    register<P>(options: { name: string; key?: string }, component: ComponentType<P>): Dispose;
  };
  layout: { selectPanel(id: string | null): void };
  uiWorkspace: { openSession(id: string): void; startSession(): void };
};
declare const window: Window & {
  __ModuleLoader__: {
    load(plugin: {
      id: string;
      factory(require: {
        (id: "react"): typeof import("react");
        (id: "react-dom"): { createPortal(node: ReactNode, target: Element): ReactNode };
      }): { inject: string[]; apply(ctx: Context): void };
    }): void;
  };
};

window.__ModuleLoader__.load({
  id: "@local/parallax-atlas",
  factory(require) {
    const React = require("react");
    const { createPortal } = require("react-dom");
    function Mark() {
      return (
        <svg
          viewBox="0 0 32 32"
          aria-hidden="true"
          width="27"
          height="27"
          fill="none"
          stroke="currentColor"
        >
          <circle cx="16" cy="16" r="8" />
          <ellipse cx="16" cy="16" rx="15" ry="5" transform="rotate(-35 16 16)" />
          <circle cx="16" cy="16" r="2" fill="currentColor" />
        </svg>
      );
    }
    return {
      inject: ["slots", "layout", "uiWorkspace"],
      apply(ctx) {
        const panel = "parallax-atlas";
        const chat = () => ctx.layout.selectPanel(null);
        function Atlas({ useSessions, useWorkspaces, useRemoteAccess }: Props) {
          const sessions = useSessions((s) => s),
            spaces = useWorkspaces((s) => s);
          const canCreate = useRemoteAccess("session/create");
          const [limit, setLimit] = React.useState(5);
          const archived = new Set(spaces.archivedSessionIds);
          const owners = new Map(
            spaces.items.flatMap((w) => w.sessionIds.map((id) => [id, w.title] as const)),
          );
          const rows = sessions.ids
            .map((id) => sessions.byId[id])
            .filter(
              (s): s is Session =>
                !!s &&
                !archived.has(s.id) &&
                s.origin !== "subagent" &&
                (!s.blank || !!s.retainedBy.mainView),
            )
            .sort((a, b) => b.updatedAt - a.updatedAt);
          const ready = sessions.phase === "ready" && spaces.phase === "ready";
          const open = (id: string) => {
            chat();
            ctx.uiWorkspace.openSession(id);
          };
          return createPortal(
            <main className="px-atlas" aria-label="Parallax observatory">
              <style>{css}</style>
              <div className="px-wrap">
                <header className="px-bar" data-window-drag="">
                  <span className="px-brand">
                    <Mark /> Parallax <i>/</i> <small>Observatory</small>
                  </span>
                  <button className="px-chat" onClick={chat}>
                    Native chat <b>↗</b>
                  </button>
                </header>
                <section className="px-hero">
                  <div className="px-intro">
                    <span className="px-label px-kicker">
                      Field atlas <i /> Series 01
                    </span>
                    <h1>PARALLAX</h1>
                    <p className="px-deck">Session observatory</p>
                    <p className="px-description">
                      Launch a new conversation or return to a session in orbit.
                    </p>
                    <div className="px-actions">
                      <button
                        className="px-launch"
                        disabled={!canCreate}
                        onClick={() => {
                          chat();
                          ctx.uiWorkspace.startSession();
                        }}
                      >
                        <span>＋</span> New session
                      </button>
                      {ready && rows[0] && (
                        <button className="px-resume" onClick={() => open(rows[0].id)}>
                          Resume latest <span>↗</span>
                        </button>
                      )}
                    </div>
                  </div>
                  <figure className="px-plate">
                    <img
                      src={plate}
                      alt="Engraved mint celestial sphere with intersecting orbital paths and a marked tracking node"
                    />
                    <figcaption>
                      <span>Fig. 01</span> Orbital projection <i /> <span>Survey plate</span>
                    </figcaption>
                  </figure>
                </section>
                <div className="px-lower">
                  <section aria-labelledby="px-index">
                    <div className="px-label px-section-label">
                      <i /> 01 / Directory
                    </div>
                    <div className="px-list-head">
                      <h2 id="px-index">Session index</h2>
                      <span className="px-label">
                        {ready ? String(rows.length).padStart(2, "0") : "—"} records
                      </span>
                    </div>
                    {!ready ? (
                      <p role="status" className="px-empty">
                        Loading sessions…
                      </p>
                    ) : rows.length === 0 ? (
                      <p className="px-empty">
                        No sessions in orbit. Start a new session to begin.
                      </p>
                    ) : (
                      <ol className="px-rows">
                        {rows.slice(0, limit).map((s, i) => (
                          <li key={s.id}>
                            <button className="px-row" onClick={() => open(s.id)}>
                              <span className="px-number">{String(i + 1).padStart(2, "0")}</span>
                              <span className="px-record">
                                <strong>{s.displayTitle || "Untitled session"}</strong>
                                <small>
                                  {owners.get(s.id) ||
                                    s.cwd?.split(/[/\\]/).filter(Boolean).at(-1) ||
                                    "Session"}
                                </small>
                              </span>
                              <time dateTime={new Date(s.updatedAt).toISOString()}>
                                {new Date(s.updatedAt).toLocaleDateString(undefined, {
                                  month: "short",
                                  day: "numeric",
                                })}
                              </time>
                              <span className="px-arrow">↗</span>
                            </button>
                          </li>
                        ))}
                      </ol>
                    )}
                    {ready && rows.length > limit && (
                      <button className="px-more" onClick={() => setLimit((n) => n + 20)}>
                        Show more sessions ↓
                      </button>
                    )}
                  </section>
                  {React.createElement("parallax-signal-log")}
                </div>
                <footer className="px-footer px-label">
                  <span>PX—01 / Parallax</span>
                  <span>Session observatory</span>
                </footer>
              </div>
            </main>,
            document.body,
          );
        }
        function ReturnButton() {
          return (
            <button
              title="Return to Parallax observatory"
              aria-label="Return to Parallax observatory"
              style={{
                display: "inline-flex",
                alignItems: "center",
                gap: 5,
                padding: "3px 8px",
                border: "1px solid currentColor",
                borderRadius: 3,
                color: "inherit",
                background: "transparent",
                cursor: "pointer",
                fontSize: 12,
              }}
              onClick={() => ctx.layout.selectPanel(panel)}
            >
              <Mark /> Parallax
            </button>
          );
        }
        ctx.slots.inject("conversation.header.leading", () =>
          ctx.slots.register({ name: "conversation.header.leading" }, ReturnButton),
        );
        ctx.slots.inject("main", () => {
          const dispose = ctx.slots.register({ name: "main", key: panel }, Atlas);
          ctx.layout.selectPanel(panel);
          return dispose;
        });
      },
    };
  },
});
