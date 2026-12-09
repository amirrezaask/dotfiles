import css from "./theme.css";

declare const window: Window & {
  __ModuleLoader__: {
    load(plugin: {
      id: string;
      factory(require: (id: string) => unknown): {
        inject?: readonly string[];
        apply(ctx: ClientContext): void;
      };
    }): void;
  };
};

type Dispose = () => void;

type ClientContext = {
  effect(setup: () => Dispose, name: string): void;
  slots: {
    inject(slot: string, register: () => Dispose): Dispose;
    register(
      options: { name: string; id: string; order?: number },
      component: unknown,
    ): Dispose;
  };
};

type Selector<Snapshot> = <Selected>(select: (snapshot: Snapshot) => Selected) => Selected;

type Workspace = {
  readonly title: string;
  readonly path: string;
  readonly sessionIds: readonly string[];
};

type WorkspaceListState = { readonly items: readonly Workspace[] };

type SessionListState = {
  readonly byId: Readonly<Record<string, { readonly cwd?: string } | undefined>>;
};

type SessionState = { readonly blank: boolean };

/**
 * Standard slot inputs. Every scope receives the Workspace and Session list
 * hooks; a Session-scoped entry additionally receives its `sessionId`, so the
 * label never has to read a global selection.
 */
type WorkspaceLabelProps = {
  readonly sessionId: string;
  readonly useSession: Selector<SessionState>;
  readonly useSessions: Selector<SessionListState>;
  readonly useWorkspaces: Selector<WorkspaceListState>;
};

/** A flat Sessions row is root-scoped: it has the list hooks but no Session hook. */
type WorkspaceChipProps = {
  readonly sessionId: string;
  readonly useSessions: Selector<SessionListState>;
  readonly useWorkspaces: Selector<WorkspaceListState>;
};

const selectWorkspaces = (snapshot: WorkspaceListState) => snapshot;
const selectSessions = (snapshot: SessionListState) => snapshot;
const selectBlank = (snapshot: SessionState) => snapshot.blank;

/** Last path segment, for a Session that no Workspace accounts for yet. */
function baseName(path: string | undefined): string | undefined {
  if (path === undefined) return undefined;
  return path.split(/[/\\]/u).filter(Boolean).at(-1);
}

/** The Workspace registry owns the title; a Session's cwd is the fallback. */
function workspaceIdentity(
  sessionId: string,
  sessions: SessionListState,
  workspaces: WorkspaceListState,
): { readonly name: string; readonly path: string | undefined } | undefined {
  const workspace = workspaces.items.find(item => item.sessionIds.includes(sessionId));
  const cwd = sessions.byId[sessionId]?.cwd;
  const name = workspace?.title ?? baseName(cwd);
  if (name === undefined || name === "") return undefined;
  return { name, path: workspace?.path ?? cwd };
}

window.__ModuleLoader__.load({
  id: "@local/amirreza-ui-claude-theme",
  factory(require) {
    const React = require("react");

    /** One muted folder mark: the label is meta, not a control. */
    function FolderGlyph() {
      return (
        <svg
          width="12"
          height="12"
          viewBox="0 0 16 16"
          fill="none"
          stroke="currentColor"
          strokeWidth="1.2"
          strokeLinecap="round"
          strokeLinejoin="round"
          aria-hidden="true"
        >
          <path d="M2.4 4.9c0-.6.5-1.1 1.1-1.1h2.7l1.3 1.3h4.9c.6 0 1.1.5 1.1 1.1v5.2c0 .6-.5 1.1-1.1 1.1H3.5c-.6 0-1.1-.5-1.1-1.1V4.9Z" />
        </svg>
      );
    }

    /**
     * The current Workspace's title, placed in the Session header and the
     * composer tool row. A blank Session's Hero already names its Workspace
     * above the input, so the label is absent there rather than repeated.
     */
    function createWorkspaceLabel(place: "header" | "composer") {
      return function WorkspaceLabel({ sessionId, useSession, useSessions, useWorkspaces }: WorkspaceLabelProps) {
        const blank = useSession(selectBlank);
        const sessions = useSessions(selectSessions);
        const workspaces = useWorkspaces(selectWorkspaces);
        const identity = workspaceIdentity(sessionId, sessions, workspaces);
        if (blank || identity === undefined) return null;
        return (
          <span
            className={`claude-workspace claude-workspace-${place}`}
            data-claude-workspace={place}
            title={identity.path}
          >
            <FolderGlyph />
            <span className="claude-workspace-text">{identity.name}</span>
          </span>
        );
      };
    }

    /**
     * The same Workspace title as the second line of a flat Sessions row. The
     * flat list mixes projects, so each thread names its own; grouped rows sit
     * under the Workspace header and hide it. The theme keeps this trailing
     * seat mounted on hover and focus so the name stays while the action strip
     * takes the top-right.
     */
    function WorkspaceRowChip({ sessionId, useSessions, useWorkspaces }: WorkspaceChipProps) {
      const sessions = useSessions(selectSessions);
      const workspaces = useWorkspaces(selectWorkspaces);
      const identity = workspaceIdentity(sessionId, sessions, workspaces);
      if (identity === undefined) return null;
      return (
        <span className="claude-workspace claude-workspace-row" data-claude-workspace="row" title={identity.path}>
          <FolderGlyph />
          <span className="claude-workspace-text">{identity.name}</span>
        </span>
      );
    }

    const HeaderWorkspaceLabel = createWorkspaceLabel("header");
    const ComposerWorkspaceLabel = createWorkspaceLabel("composer");

    return {
      inject: ["slots"],
      apply(ctx) {
        ctx.effect(() => {
          const style = document.createElement("style");
          style.dataset.claudeTheme = "";
          style.textContent = css;
          document.head.append(style);
          return () => style.remove();
        }, "claude theme: stylesheet");

        ctx.slots.inject("conversation.session.header.actions", () =>
          ctx.slots.register(
            { name: "conversation.session.header.actions", id: "claude.workspace", order: -10 },
            HeaderWorkspaceLabel,
          ));

        ctx.slots.inject("conversation.input.left", () =>
          ctx.slots.register(
            { name: "conversation.input.left", id: "claude.workspace", order: 0 },
            ComposerWorkspaceLabel,
          ));

        ctx.slots.inject("sidebar.session.row.trailing", () =>
          ctx.slots.register(
            { name: "sidebar.session.row.trailing", id: "claude.workspace-chip", order: 0 },
            WorkspaceRowChip,
          ));
      },
    };
  },
});
