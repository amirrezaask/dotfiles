# designDNA

Design-language references for coding agents and source components for shadcn projects. The first collection covers Anthropic's dense product UI and warm editorial styling, with light and dark palettes for both.

| Collection | Agent skill | Components |
| --- | --- | --- |
| Anthropic | [Design guide, tokens, and web and GPUI examples](skills/anthropic-design/SKILL.md) | [React and CSS source](registry/anthropic) |
| Vice Mobile | [GTA VI phone research and usage](registry/vice/README.md) | [Theme](registry/vice/tokens.css) · [Interactive preview source](examples/vice) |
| OpenAI | [ChatGPT mobile interaction guide and sources](registry/openai/README.md) | [Product and brand tokens](registry/openai/tokens.css) |

## Install the skill

Run this from the project where you want the skill. Replace the path with your local designDNA checkout.

```sh
npx skills add /path/to/designDNA --skill anthropic-design --agent codex --yes
```

Once the repository is published on GitHub, you can install by repository name.

```sh
npx skills add amirrezaask/designDNA --skill anthropic-design --agent codex --yes
```

Use `--list` after the source to discover available skills. The CLI requires Node.js 22.20 or newer and supports project and global installs. [Skills CLI documentation](https://github.com/vercel-labs/skills)

## shadcn components

The Anthropic theme covers the standard shadcn UI catalog. Use the usual shadcn imports for components such as Button, Select, Dialog, Calendar, Chart, Sidebar, and Sonner. Both the dense product register and the warm brand register support light and dark mode.

### Install the full catalog

Build the local registry in the designDNA checkout.

```sh
npm ci
npm run build
```

From a shadcn project with Tailwind CSS v4 and `tailwind.cssVariables: true`, run the install command for its component library.

```sh
# Radix UI
npx shadcn@latest add /path/to/designDNA/dist/registry/anthropic.json

# Base UI, including its Toast component
npx shadcn@latest add /path/to/designDNA/dist/registry/anthropic.json toast
```

The bundle installs 63 Radix UI components or 64 Base UI components with Toast. Form, Date Picker, and Data Table use the installed Field, Calendar, Popover, and Table primitives. You can also use shadcn's `add --all` to install any additions to your configured library. [shadcn component catalog](https://ui.shadcn.com/docs/components)

If a strict TypeScript build reports `TS6133` on Base UI's generated `scroll-area.tsx`, remove its unused `import * as React from "react"` line.

Once the repository is published on GitHub, use `amirrezaask/designDNA/anthropic` in place of the local JSON path. [shadcn GitHub registry guide](https://ui.shadcn.com/docs/registry/github)

### Apply the theme

Import the stylesheet once in the application entry or root layout.

```tsx
import "@/components/ui/anthropic/tokens.css"
```

Add the theme class to the root element. Dialogs, menus, and other portaled components can then inherit the same colors as the page.

```html
<html class="dd-anthropic-theme" data-anthropic-register="product">
```

Use `data-anthropic-register="brand"` for warm surfaces and serif headings. Keep your existing dark-mode provider and have it toggle the `dark` class on `<html>`. The stylesheet follows that class. For example, a dark brand document uses `class="dd-anthropic-theme dark"`.

For a section that needs its own register or color mode, use `AnthropicTheme` with `register="product" | "brand"` and `mode="system" | "light" | "dark"`. If the section opens a portal, use the app-wide theme or direct the portal into the themed section when the primitive exposes a container prop.

### Theme an existing component set

Use `anthropic-theme.json` in place of `anthropic.json` to install the stylesheet by itself. After publication the GitHub item is `amirrezaask/designDNA/anthropic-theme`. You can also copy the stylesheet directly and activate it with the same root class. [Theme stylesheet](registry/anthropic/tokens.css)

The full bundle also includes `AnthropicTheme`, `AnthropicButton`, `AnthropicTextarea`, and `AnthropicCard` under `@/components/ui/anthropic` when you use the default UI alias. Those React components and their stylesheet can be copied into a React TypeScript project. [Component source](registry/anthropic)

## Rex Terminal

[OpenAI Light](themes/rex/OpenAI%20Light) and [OpenAI Dark](themes/rex/OpenAI%20Dark) match Codex Desktop 26.1212.32238. Light uses the default white surface, `#1a1c1f` text and blue `#339cff` cursor. Dark uses the configured `#181818` surface, white text and gold `#f6c543` cursor. The selection uses each accent background at contrast 45 or 60 respectively. ANSI red, green and magenta use the desktop diff and skill colors in the normal dark and bright light slots. The remaining ANSI shades are terminal adaptations, including custom cyan and visible grays for white on light backgrounds.

[Anthropic Light](themes/rex/Anthropic%20Light) and [Anthropic Dark](themes/rex/Anthropic%20Dark) carry the exact Claude desktop product palette into Rex: neutral ground backgrounds (`#f9f9f9` / `#0b0b0b`), a clay-emphasized/clay cursor (`#ba5b3c` / `#d97757`), and 16 ANSI colors mapped from the measured Claude status roles and gray/blue/green ramps (see [tokens](skills/anthropic-design/references/tokens.md)).

In Rex, go to **Settings → Themes → Import Theme** and import both files. Choose the matching Light and Dark files under **Light Mode** and **Dark Mode**. The files use the Ghostty theme format supported by Rex. [Rex theme settings](https://www.superlogical.com/rex/docs/reference/mac-settings#themes)

## Google Chrome

### Follow the system appearance

Open **Customize Chrome** on a New Tab and choose **Device** under **Appearance**. Open **Custom color** and set the hue near **15°**, just past red toward orange. Chrome uses this clay hue to generate its light and dark palettes. If a custom theme is active, use **Settings → Appearance → Reset to default** before choosing the color. [Chrome appearance settings](https://support.google.com/chrome/answer/11032183)

For a sidebar layout like Claude desktop, right-click the tab strip and choose **Show Tabs Vertically**. [Chrome vertical tabs](https://blog.google/products-and-platforms/products/chrome/new-chrome-productivity-features/)

### Use the Claude desktop palette

[Anthropic Light](themes/chrome/anthropic-light) and [Anthropic Dark](themes/chrome/anthropic-dark) bring the exact Claude desktop surfaces to Chrome's tabs, toolbar, address bar, and New Tab page: sidebar `#fafafa` / `#1f1f1f` frame, page `#ffffff` / `#191919` toolbar and active tab, and `#f9f9f9` / `#0b0b0b` ground for inactive tabs and the omnibox. Chrome’s theme manifest accepts one fixed palette, so each file is installed separately. [Chrome theme manifest](https://developer.chrome.com/docs/extensions/develop/ui/themes)

1. Open `chrome://extensions` and enable **Developer mode**.
2. Click **Load unpacked** and select `themes/chrome/anthropic-light` or `themes/chrome/anthropic-dark` in your designDNA checkout.

To switch variants, repeat **Load unpacked** with the other folder. To restore Chrome’s default theme, use **Settings → Appearance → Reset to default**. [Chrome’s local loading instructions](https://developer.chrome.com/docs/extensions/get-started/tutorial/hello-world#load-unpacked)

## Add a design language

1. Put the skill in `skills/<language>-design/` with a self-contained `SKILL.md`, source references, and any relevant examples.
2. Put original React components and scoped styles in `registry/<language>/` and declare the installable item in [registry.json](registry.json).
3. Confirm that `npx skills add . --list` discovers the skill and that the built registry item installs into a shadcn project. Check the components in light and dark modes at mobile and desktop widths.

See the [roadmap](ROADMAP.md) for proposed collections.
