/** Host registration for the saved interface zoom level. */
import z from "@deepseek-ai/schemastery";

/** Interface zoom saved in the profile's settings document and applied by the Client. */
export const Config = z.object({
  zoom: z.number().min(0.5).max(3).default(1).volatile(),
});

export type ZoomConfig = {
  /** Whole-interface zoom level; 1 is the unscaled interface. */
  zoom: number;
};

/** The zoom runs entirely in the browser Client. */
export function apply(): void {
  return undefined;
}
