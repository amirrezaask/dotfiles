# Vice Mobile

A shadcn theme inspired by the iFruit interface on Jason and Lucia’s phones in Grand Theft Auto VI.

## Open the interactive preview

From the design skill directory, run the following commands.

```sh
cd examples/vice
npm ci
npm run build
open dist/index.html
```

The generated HTML is self-contained and works offline. Use the launcher or the selector beneath each phone. Press the lower bezel to return home. On narrow screens swipe between phones. Theme CSS shows the same stylesheet shipped in the registry and lets you download it. Run `npm test` with Google Chrome installed for the offline browser checks.

Each screen is an independent demo. Switching apps resets local data. The Jason and Lucia controls change the sample profile, conversation partner, case and wallpaper. The profile colors, icons, example data and interactions are original interpretations. Music only cycles sample track names. Messages, trips and transfers stay in the preview.

## Install

Build the registry with `npm ci && npm run build` in the design skill directory. In a Tailwind v4 shadcn project using CSS variables, choose one command.

```sh
# Theme only
npx shadcn add /path/to/dotfiles/.agents/skills/design/dist/registry/vice-theme.json

# Theme plus Button, Input, Progress and Switch
npx shadcn add /path/to/dotfiles/.agents/skills/design/dist/registry/vice.json
```

Import the stylesheet after your global styles. Apply the class to the document root when using portaled menus or dialogs.

```tsx
import "@/components/ui/vice/tokens.css"
import { Button } from "@/components/ui/button"

export function TripAction() {
  return (
    <section className="dd-vice dark p-3" data-vice="ride">
      <Button>Book Ryde</Button>
    </section>
  )
}
```

Use `dd-vice` alone for light mode or add `dark`. An explicit `light` class keeps the theme tokens light under a dark ancestor. Optional `data-vice` values are `ride` and `fitness` in dark mode, and `news` and `buckme` in light mode. Use semantic shadcn utilities so colors follow the active app.

## Visual evidence

[Rockstar’s VI gallery](https://www.rockstargames.com/VI) provides world context. The detailed references below come from [All Things How’s illustrated phone guide](https://allthings.how/gta-6-phone-apps/). The camera angle, lighting and screen reflections vary. Hex values, font choices and spacing are estimates for the web.

| Reference | What to carry into an app |
| --- | --- |
| [Launcher](https://static.allthings.how/wp-content/uploads/2026/11/01-phone-home-13-apps.webp) | Four columns of circular icons, red dots, a thin white focus ring and one caption near the bottom. Keep the translucent panel and layered color on the home screen. |
| [Fitness](https://static.allthings.how/wp-content/uploads/2026/11/06-fitness-app-1.webp) | On near-black, pair each pastel dial with a matching horizontal bar. Put the level in secondary text and outline the selected row. |
| [RydeMe](https://static.allthings.how/wp-content/uploads/2026/11/08-rydeme-trip-details.webp) | Use a full-width pink title strip, plum rows, mint location icon and a bottom action area with one outlined choice. |
| [Settings](https://static.allthings.how/wp-content/uploads/2026/12/01-phone-settings.webp) and [News](https://static.allthings.how/wp-content/uploads/2026/11/03-news-app.webp) | Use closely spaced pale rows, dark text and a thin colored selection border. |
| [BuckMe](https://static.allthings.how/wp-content/uploads/2026/11/07-buckme-home.webp) | Reserve the purple gradient for the account balance. Give amounts more visual weight than labels. |

Keep controls flat with modest corners and a single selection outline. The device frames and showcase backdrop live in the example only. The [shadcn New York primitives](https://ui.shadcn.com/r/styles/new-york-v4/button.json) in the preview use local utility imports and retain their [MIT license](../../examples/vice/ui/LICENSE.md).
