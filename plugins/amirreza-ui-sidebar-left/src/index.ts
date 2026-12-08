/** Host registration for the saved Threads view. */
import z from "@deepseek-ai/schemastery";

/** Threads view saved in the profile's settings document and adopted by the Client. */
export const Config = z.object({
  view: z.union([z.const("workspace"), z.const("recent")]).default("workspace").volatile(),
  showArchived: z.boolean().default(false).volatile(),
});

/** The Threads view runs entirely in the browser Client. */
export function apply(): void {
  return undefined;
}
