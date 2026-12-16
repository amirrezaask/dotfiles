# designDNA

Design-language references for coding agents and source components for shadcn projects. The first collection covers Anthropic's dense product UI and warm editorial styling, with light and dark palettes for both.

| Collection | Agent skill | Components |
| --- | --- | --- |
| Anthropic | [Design guide, tokens, and web and GPUI examples](languages/anthropic/README.md) | [React and CSS source](registry/anthropic) |
| Vice Mobile | [GTA VI phone research and usage](languages/vice/README.md) | [Theme](languages/vice/tokens.css) · [Interactive preview source](examples/vice) |
| OpenAI | [ChatGPT mobile interaction guide and sources](languages/openai/README.md) | [Product and brand tokens](languages/openai/tokens.css) |

## Install the skill

Run `./sync --agents` from dotfiles. Run the registry commands below from `.agents/skills/design/`.

## shadcn components

The Anthropic theme covers the standard shadcn UI catalog. Use the usual shadcn imports for components such as Button, Select, Dialog, Calendar, Chart, Sidebar, and Sonner. Both the dense product register and the warm brand register support light and dark mode.

### Install the full catalog

Build the local registry in the skill directory.

```sh
npm ci
npm run build
```

From a shadcn project with Tailwind CSS v4 and `tailwind.cssVariables: true`, run the install command for its component library.

```sh
# Radix UI
npx shadcn@latest add /path/to/dotfiles/.agents/skills/design/dist/registry/anthropic.json

# Base UI, including its Toast component
npx shadcn@latest add /path/to/dotfiles/.agents/skills/design/dist/registry/anthropic.json toast
```

The bundle installs 63 Radix UI components or 64 Base UI components with Toast. Form, Date Picker, and Data Table use the installed Field, Calendar, Popover, and Table primitives. You can also use shadcn's `add --all` to install any additions to your configured library. [shadcn component catalog](https://ui.shadcn.com/docs/components)

If a strict TypeScript build reports `TS6133` on Base UI's generated `scroll-area.tsx`, remove its unused `import * as React from "react"` line.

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

Use `anthropic-theme.json` in place of `anthropic.json` to install the stylesheet by itself. You can also copy the stylesheet directly and activate it with the same root class. [Theme stylesheet](languages/anthropic/tokens.css)

The full bundle also includes `AnthropicTheme`, `AnthropicButton`, `AnthropicTextarea`, and `AnthropicCard` under `@/components/ui/anthropic` when you use the default UI alias. Those React components and their stylesheet can be copied into a React TypeScript project. [Component source](registry/anthropic)

## Add a design language

Create `languages/<name>/README.md` and `tokens.css` together. Link the guide from [SKILL.md](SKILL.md).
Put optional React components under `registry/<name>/` and declare installable files in [registry.json](registry.json).
Build the registry and check both color modes on mobile and desktop. See the [roadmap](ROADMAP.md).
