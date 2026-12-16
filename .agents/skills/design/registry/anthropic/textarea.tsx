import type { TextareaHTMLAttributes } from "react";

export type AnthropicTextareaVariant = "default" | "composer";

export type AnthropicTextareaProps = TextareaHTMLAttributes<HTMLTextAreaElement> & {
  variant?: AnthropicTextareaVariant;
};

/** A native textarea with a compact field style or a roomier composer surface. */
export function AnthropicTextarea({
  variant = "default",
  rows = 3,
  className,
  ...props
}: AnthropicTextareaProps) {
  return (
    <textarea
      {...props}
      rows={rows}
      className={
        className ? `dd-anthropic-textarea ${className}` : "dd-anthropic-textarea"
      }
      data-variant={variant}
    />
  );
}
