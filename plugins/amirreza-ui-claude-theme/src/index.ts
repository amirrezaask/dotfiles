/**
 * Host registration for the Claude design theme. The theme is a browser-only
 * presentation layer: a single stylesheet that maps the Harness `--dsw-*`
 * tokens onto the Claude desktop palette and restyles the few surfaces tokens
 * cannot reach (assistant prose, hero, user bubble).
 */

/** Nothing to register on the Host; the Client half owns the stylesheet. */
export function apply(): void {
  return undefined;
}
