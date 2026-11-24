import type { ComponentProps, ReactNode, RefObject } from "react";

type ButtonProps = ComponentProps<"button"> & {
  variant?: "ghost" | "secondary";
  size?: "icon-sm" | "xs";
};

type SidebarMenuButtonProps = ComponentProps<"button"> & { isActive?: boolean };

type SidebarThreadCardProps = Omit<SidebarMenuButtonProps, "children" | "title"> & {
  title: string;
  workspace: string;
  badge: { initials: string; tone: number };
  activity: ReactNode;
  detail?: ReactNode;
};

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

  function SearchInput(props: Omit<ComponentProps<"input">, "type">) {
    return (
      <span className="dsh-core-ui-search">
        <svg
          aria-hidden="true"
          width="16"
          height="16"
          viewBox="0 0 20 20"
          fill="none"
          stroke="currentColor"
          strokeWidth="1.5"
          strokeLinecap="round"
        >
          <path d="M8.5 14a5.5 5.5 0 1 0 0-11 5.5 5.5 0 0 0 0 11z M13 13l4 4" />
        </svg>
        <Input {...props} type="search" />
      </span>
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

  function SidebarThreadCard({
    title,
    workspace,
    badge,
    activity,
    detail,
    className = "",
    ...props
  }: SidebarThreadCardProps) {
    return (
      <SidebarMenuButton
        {...props}
        title={title}
        className={`dsh-core-ui-thread-card ${className}`}
      >
        <span className="dsh-core-ui-thread-meta">
          <span className="dsh-core-ui-thread-mark" data-tone={badge.tone} aria-hidden="true">
            {badge.initials}
          </span>
          <span className="dsh-core-ui-thread-text">{workspace}</span>
          {activity}
        </span>
        <span className="dsh-core-ui-thread-text dsh-core-ui-thread-title">{title}</span>
        {detail && <span className="dsh-core-ui-thread-detail">{detail}</span>}
      </SidebarMenuButton>
    );
  }

  function SidebarGroup({
    label,
    action,
    children,
    ...props
  }: ComponentProps<"details"> & { label: ReactNode; action?: ReactNode }) {
    const disclosure = (
      <details {...props} data-slot="sidebar-group" data-dsh-animate-in="disclosure">
        <summary>{label}</summary>
        <div data-dsh-disclosure-content="">{children}</div>
      </details>
    );

    return action ? (
      <div className="dsh-core-ui-group-with-action">
        {disclosure}
        <div className="dsh-core-ui-group-action">{action}</div>
      </div>
    ) : (
      disclosure
    );
  }

  return {
    Button,
    Input,
    SearchInput,
    Dialog,
    Popover,
    SidebarMenuButton,
    SidebarThreadCard,
    SidebarGroup,
  };
}
