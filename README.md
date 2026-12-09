# designDNA

Design-language references for coding agents and source components for shadcn projects. The first collection covers Anthropic's dense product UI and warm editorial styling, with light and dark palettes for both.

| Collection | Agent skill | Components |
| --- | --- | --- |
| Anthropic | [Design guide, tokens, and web and GPUI examples](skills/anthropic-design/SKILL.md) | [React and CSS source](registry/anthropic) |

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

Build the local registry from the designDNA checkout.

```sh
npm ci
npm run build
```

Run the install command from a project already configured for shadcn.

```sh
npx shadcn@latest add /path/to/designDNA/dist/registry/anthropic.json
```

Once the repository is published on GitHub, you can install directly from its source registry. See the [shadcn GitHub registry guide](https://ui.shadcn.com/docs/registry/github).

```sh
npx shadcn@latest add amirrezaask/designDNA/anthropic
```

The registry adds `AnthropicTheme`, `AnthropicButton`, `AnthropicTextarea`, `AnthropicCard`, and their shared stylesheet under your shadcn UI alias. Here is a compact form using the brand palette and the device's color scheme.

```tsx
import {
  AnthropicButton,
  AnthropicCard,
  AnthropicTextarea,
  AnthropicTheme,
} from "@/components/ui/anthropic"
import "@/components/ui/anthropic/tokens.css"

export function Notes({ onSave }: { onSave: (note: string) => void }) {
  return (
    <AnthropicTheme register="brand" mode="system">
      <AnthropicCard>
        <form
          className="grid gap-3"
          onSubmit={(event) => {
            event.preventDefault()
            const data = new FormData(event.currentTarget)
            onSave(String(data.get("note")))
          }}
        >
          <label htmlFor="note">Note</label>
          <AnthropicTextarea id="note" name="note" required />
          <AnthropicButton type="submit">Save note</AnthropicButton>
        </form>
      </AnthropicCard>
    </AnthropicTheme>
  )
}
```

Use `register="product"` for denser UI and `mode="light"` or `mode="dark"` for an explicit appearance. You can also copy the files into a React TypeScript project and import the same stylesheet alongside them. [Component source](registry/anthropic)

## Add a design language

1. Put the skill in `skills/<language>-design/` with a self-contained `SKILL.md`, source references, and any relevant examples.
2. Put original React components and scoped styles in `registry/<language>/` and declare the installable item in [registry.json](registry.json).
3. Confirm that `npx skills add . --list` discovers the skill and that the built registry item installs into a shadcn project. Check the components in light and dark modes at mobile and desktop widths.

See the [roadmap](ROADMAP.md) for proposed collections.
