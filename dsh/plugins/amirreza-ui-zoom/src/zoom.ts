/** Interface zoom levels and the keyboard gestures that drive them. */

/** Browser-style zoom steps in ascending order. */
export const ZOOM_STEPS = [0.5, 0.67, 0.75, 0.8, 0.9, 1, 1.1, 1.25, 1.5, 1.75, 2, 2.5, 3] as const;

/** Zoom level when the saved setting is absent or unusable. */
export const DEFAULT_ZOOM = 1;

/** Smallest accepted zoom level; mirrors the Host Config schema. */
export const ZOOM_MIN = 0.5;

/** Largest accepted zoom level; mirrors the Host Config schema. */
export const ZOOM_MAX = 3;

/** One zoom command resolved from a keyboard gesture. */
export type ZoomAction = "in" | "out" | "reset";

/** Gesture fields a zoom binding reads; a subset of KeyboardEvent. */
export type ZoomGesture = {
  /** Physical key code, independent of the active keyboard layout. */
  code: string;
  /** Command key on macOS. */
  metaKey: boolean;
  /** Control key on Windows and Linux. */
  ctrlKey: boolean;
  /** Option or Alt. */
  altKey: boolean;
  /** Shift. */
  shiftKey: boolean;
  /** Held-key repetition. */
  repeat: boolean;
  /** Input-method composition in progress. */
  isComposing?: boolean;
};

/**
 * Clamp one configured level into the accepted range.
 * @param value - stored or default level.
 * @returns a finite level between the accepted bounds.
 */
export function clampZoom(value: unknown): number {
  return typeof value === "number" && Number.isFinite(value)
    ? Math.min(ZOOM_MAX, Math.max(ZOOM_MIN, value))
    : DEFAULT_ZOOM;
}

/**
 * Next step from the current level in the requested direction.
 * @param current - active level, clamped into the accepted range.
 * @param direction - 1 to zoom in, -1 to zoom out.
 * @returns the next step, or the bound when the level is already at the edge.
 */
export function stepZoom(current: number, direction: 1 | -1): number {
  const level = clampZoom(current);
  const next =
    direction === 1
      ? ZOOM_STEPS.find((step) => step > level)
      : ZOOM_STEPS.findLast((step) => step < level);

  return next ?? (direction === 1 ? ZOOM_MAX : ZOOM_MIN);
}

/**
 * Resolve the desktop zoom gestures: Command/Control plus `+`, `-`, or `0`.
 * @param gesture - physical key and modifiers of one keydown.
 * @param mac - whether the visiting platform uses Command as its primary modifier.
 * @returns the zoom command, or null when the gesture belongs to another action.
 */
export function zoomAction(gesture: ZoomGesture, mac: boolean): ZoomAction | null {
  if (gesture.repeat || gesture.isComposing === true || gesture.altKey) return null;

  const primary = mac ? gesture.metaKey && !gesture.ctrlKey : gesture.ctrlKey && !gesture.metaKey;

  if (!primary) return null;
  if (!gesture.shiftKey && (gesture.code === "Digit0" || gesture.code === "Numpad0")) return "reset";
  if (gesture.code === "Equal" || gesture.code === "NumpadAdd") return "in";
  if (gesture.code === "Minus" || gesture.code === "NumpadSubtract") return "out";

  return null;
}
