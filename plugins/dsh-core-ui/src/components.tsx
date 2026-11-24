import type { ComponentProps, ReactNode, RefObject } from "react";

type ButtonProps = ComponentProps<"button"> & {
  variant?: "ghost" | "secondary";
  size?: "icon-sm" | "xs";
};

type SidebarMenuButtonProps = ComponentProps<"button"> & { isActive?: boolean };

type DialogProps = Omit<ComponentProps<"dialog">, "open" | "ref" | "onCancel" | "onClick"> & {
  initialFocusRef?: RefObject<HTMLElement | null>;
  onDismiss: () => void;
};

type PopoverProps = { trigger: ReactNode; children: ReactNode };

export type CoreUi = ReturnType<typeof createComponents>;

export function createComponents(React: typeof import("react")) {
  // Adapted from the shadcn/ui New York registry; scoped CSS uses DSH theme tokens.
  function Button({
    className = "",
    type = "button",
    variant = "ghost",
    size = "icon-sm",
    ...props
  }: ButtonProps) {
    return (
      <button
        {...props}
        type={type}
        data-slot="button"
        data-variant={variant}
        data-size={size}
        className={`dsh-core-ui-button ${className}`}
      />
    );
  }

  function Input({ className = "", type = "text", ...props }: ComponentProps<"input">) {
    return (
      <input
        {...props}
        type={type}
        data-slot="input"
        className={`dsh-core-ui-input ${className}`}
      />
    );
  }

  function Dialog({ className = "", initialFocusRef, onDismiss, ...props }: DialogProps) {
    const dialog = React.useRef<HTMLDialogElement>(null);

    React.useLayoutEffect(() => {
      const element = dialog.current;
      element?.showModal();
      initialFocusRef?.current?.focus();

      return () => {
        element?.close();
      };
    }, [initialFocusRef]);

    return (
      <dialog
        {...props}
        ref={dialog}
        role="dialog"
        aria-modal="true"
        className={`dsh-core-ui-dialog ${className}`}
        data-dsh-animate-in="dialog"
        onCancel={(event) => {
          event.preventDefault();
          onDismiss();
        }}
        onClick={(event) => {
          if (event.target === event.currentTarget) onDismiss();
        }}
      />
    );
  }

  function Popover({ trigger, children }: PopoverProps) {
    const id = React.useId();

    return (
      <>
        <Button popoverTarget={id} variant="secondary" size="xs">
          {trigger}
        </Button>
        <div id={id} popover="auto" className="dsh-core-ui-popover" data-dsh-animate-in="popover">
          {children}
        </div>
      </>
    );
  }

  // Adapted from shadcn/ui SidebarMenuButton, without an extra sidebar provider.
  function SidebarMenuButton({
    className = "",
    type = "button",
    isActive = false,
    ...props
  }: SidebarMenuButtonProps) {
    return (
      <button
        {...props}
        type={type}
        data-slot="sidebar-menu-button"
        data-active={isActive}
        className={`dsh-core-ui-sidebar-menu-button ${className}`}
      />
    );
  }

  function SidebarGroup({
    label,
    children,
    ...props
  }: ComponentProps<"details"> & { label: ReactNode }) {
    return (
      <details {...props} data-slot="sidebar-group" data-dsh-animate-in="disclosure">
        <summary>{label}</summary>
        <div data-dsh-disclosure-content="">{children}</div>
      </details>
    );
  }

  return { Button, Input, Dialog, Popover, SidebarMenuButton, SidebarGroup };
}
