import type { ComponentProps, ComponentType, ReactNode, RefObject } from "react";

declare global {
  interface Window {
    __ModuleLoader__: {
      load(plugin: {
        id: string;
        factory(require: (id: "react") => typeof import("react")): {
          inject: string[];
          apply(ctx: SpotlightContext): void;
        };
      }): void;
    };
  }
}

export type { SpotlightContext };

type Dispose = () => void;

type Modifier = "primary" | "alt" | "shift";

type Binding = { code: "KeyK"; modifiers: Modifier[] };

type SpotlightContext = {
  coreUi: {
    Button: ComponentType<ComponentProps<"button">>;
    Input: ComponentType<ComponentProps<"input">>;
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
    Dialog: ComponentType<
      Omit<ComponentProps<"dialog">, "open" | "ref" | "onCancel" | "onClick"> & {
        initialFocusRef?: RefObject<HTMLElement | null>;
        onDismiss: () => void;
      }
    >;
  };
  effect(effect: () => Dispose, name: string): void;
  locale: {
    register(namespace: string, dictionaries: { en: Dictionary; zh: Dictionary }): Dispose;
    bind(namespace: string): (key: string) => string;
  };
  slots: {
    inject(slot: string, register: () => Dispose): Dispose;
    register<P>(
      options: { name: string; id: string; locale: string },
      component: ComponentType<P>,
    ): Dispose;
  };
  shortcuts: {
    register(command: {
      id: string;
      label: () => string;
      aliases: string[];
      defaults: Partial<Record<`${"desktop" | "web"}:${"macos" | "windows" | "linux"}`, Binding>>;
      regions: string[];
      modals: string[];
      resolve(context: {
        modal: string | null;
      }): { status: "pass" } | { status: "handled"; run(): void };
    }): Dispose;
  };
  uiWorkspace: { openSession(id: string): void };
};

type Dictionary = { [key: string]: string };
