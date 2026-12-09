import type { ButtonHTMLAttributes } from "react";

export type AnthropicButtonVariant =
  | "primary"
  | "secondary"
  | "ghost"
  | "brand"
  | "destructive";

export type AnthropicButtonProps = ButtonHTMLAttributes<HTMLButtonElement> & {
  variant?: AnthropicButtonVariant;
};

/** A compact, keyboard-accessible button with native button semantics. */
export function AnthropicButton({
  variant = "primary",
  type = "button",
  className,
  ...props
}: AnthropicButtonProps) {
  return (
    <button
      {...props}
      type={type}
      className={
        className ? `dd-anthropic-button ${className}` : "dd-anthropic-button"
      }
      data-variant={variant}
    />
  );
}
