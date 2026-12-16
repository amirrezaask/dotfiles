import type { ComponentPropsWithoutRef } from "react";

export type AnthropicRegister = "product" | "brand";
export type AnthropicMode = "system" | "light" | "dark";

export type AnthropicThemeProps = ComponentPropsWithoutRef<"div"> & {
  register?: AnthropicRegister;
  mode?: AnthropicMode;
};

/** Scopes the product or brand register and color mode to its children. */
export function AnthropicTheme({
  register = "product",
  mode = "system",
  className,
  ...props
}: AnthropicThemeProps) {
  return (
    <div
      {...props}
      className={
        className ? `dd-anthropic-theme dd-anthropic-theme-scope ${className}` : "dd-anthropic-theme dd-anthropic-theme-scope"
      }
      data-anthropic-register={register}
      data-anthropic-mode={mode === "system" ? undefined : mode}
    />
  );
}
