---
name: design
description: Choose and apply a design language for frontend work, responsive prototypes, shadcn components and GPUI apps. Includes Claude and Anthropic, ChatGPT and OpenAI, and Vice Mobile.
---

# Design

1. Check the project's existing theme and the requested visual direction. If AMIRREZA has not picked a language, present the available options and ask which to use. Respect an explicit choice.
2. Discover languages under `languages/*/README.md`. Read only the chosen guide and the references needed for the target stack.
   - [Anthropic](languages/anthropic/README.md) covers Claude product surfaces, warm editorial pages, web and GPUI.
   - [OpenAI](languages/openai/README.md) covers ChatGPT mobile interaction and OpenAI product and brand colors.
   - [Vice Mobile](languages/vice/README.md) covers flat mobile surfaces, app accents and the [interactive preview](examples/vice/main.tsx).
3. Use the language's tokens. For shadcn, follow the [registry instructions](README.md#shadcn-components). Keep the existing component library where practical.
4. Check the core interaction, keyboard focus, contrast and wrapping on narrow and wide screens. Verify light and dark states where supported.
