import type { HTMLAttributes } from "react";

export type AnthropicCardProps = HTMLAttributes<HTMLDivElement>;

/** A quiet raised surface for grouping related content. */
export function AnthropicCard({ className, ...props }: AnthropicCardProps) {
  return (
    <div
      {...props}
      className={className ? `dd-anthropic-card ${className}` : "dd-anthropic-card"}
    />
  );
}
