import type { PaletteProps } from "./client.tsx";

// The Harness renderer invokes each slot hook's selector; omission is not supported.
type RequiresSelector<Required extends true> = Required;

export type SessionSelectorRequired = RequiresSelector<
  [] extends Parameters<PaletteProps["useSessions"]> ? false : true
>;

export type WorkspaceSelectorRequired = RequiresSelector<
  [] extends Parameters<PaletteProps["useWorkspaces"]> ? false : true
>;

export type SessionStatusSelectorRequired = RequiresSelector<
  [] extends Parameters<PaletteProps["useSessionStatus"]> ? false : true
>;
