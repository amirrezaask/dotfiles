# OpenAI and ChatGPT mobile

Import [tokens.css](tokens.css) and put `data-dna="openai" data-theme="light"` or `data-dna="openai" data-theme="dark"` on the same root. Set background, color and font from `--background`, `--foreground` and `--font-sans`. Keep portals inside that scope.

## Evidence and limits · 2026-12-16

- [OpenAI Apps SDK UI 0.2.2](https://www.npmjs.com/package/@openai/apps-sdk-ui/v/0.2.2) supplies the product values. Compare dist/es/styles/variables-primitive.css and variables-semantic.css. Resolve mode-dependent grays before mapping semantic roles. Borders use the alpha base at the specified opacity. The font stack is abbreviated. The shadcn aliases are local choices.
- [OpenAI.com](https://openai.com/) stylesheet 38xgkfycn3w94.css supplies the separate editorial background, OpenAI Sans family names and six chart grays. Use `data-dna="openai-brand"` for this small reference palette. Provide a licensed font or allow system fallback.
- The [ChatGPT UI guidelines](https://developers.openai.com/apps-sdk/concepts/ui-guidelines/) inform the interaction guidance below. The public web shell returned a Codex preset during sampling. These are published OpenAI product tokens and a mobile interpretation. Native iOS and Android measurements remain unverified.

## Interaction guidance

Use one reading column. Put navigation behind a leading drawer on small screens. Keep the current context in a compact header and occasional actions in an overflow menu. Mirror placement in RTL. Use simple line icons, readable system text and a quiet secondary surface for the drawer.

Reserve a rounded, elevated composer for the action repeated most often. Anchor it above the safe area with a high-contrast submit control. Let users edit values in place and undo the last submission. Keep supporting information inline and move detailed choices into dismissible sheets. Use a 4px spacing scale, 16px body, 14px secondary labels, 44px minimum touch targets and 24px composer corners as starting points. Test both themes, keyboard focus, large type and reduced motion.
