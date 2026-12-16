# Application themes

## Rex Terminal

[OpenAI Light](openai/rex/OpenAI%20Light) and [OpenAI Dark](openai/rex/OpenAI%20Dark) match Codex Desktop 26.1212.32238. Light uses the default white surface, `#1a1c1f` text and blue `#339cff` cursor. Dark uses the configured `#181818` surface, white text and gold `#f6c543` cursor. The selection uses each accent background at contrast 45 or 60 respectively. ANSI red, green and magenta use the desktop diff and skill colors in the normal dark and bright light slots. The remaining ANSI shades are terminal adaptations, including custom cyan and visible grays for white on light backgrounds.

[Anthropic Light](anthropic/rex/Anthropic%20Light) and [Anthropic Dark](anthropic/rex/Anthropic%20Dark) carry the exact Claude desktop product palette into Rex: neutral ground backgrounds (`#f9f9f9` / `#0b0b0b`), a clay-emphasized/clay cursor (`#ba5b3c` / `#d97757`), and 16 ANSI colors mapped from the measured Claude status roles and gray/blue/green ramps (see [tokens](../.agents/skills/design/languages/anthropic/references/tokens.md)).

In Rex, go to **Settings → Themes → Import Theme** and import both files. Choose the matching Light and Dark files under **Light Mode** and **Dark Mode**. The files use the Ghostty theme format supported by Rex. [Rex theme settings](https://www.superlogical.com/rex/docs/reference/mac-settings#themes)

## Google Chrome

### Follow the system appearance

Open **Customize Chrome** on a New Tab and choose **Device** under **Appearance**. Open **Custom color** and set the hue near **15°**, just past red toward orange. Chrome uses this clay hue to generate its light and dark palettes. If a custom theme is active, use **Settings → Appearance → Reset to default** before choosing the color. [Chrome appearance settings](https://support.google.com/chrome/answer/11032183)

For a sidebar layout like Claude desktop, right-click the tab strip and choose **Show Tabs Vertically**. [Chrome vertical tabs](https://blog.google/products-and-platforms/products/chrome/new-chrome-productivity-features/)

### Use the Claude desktop palette

[Anthropic Light](anthropic/chrome/anthropic-light) and [Anthropic Dark](anthropic/chrome/anthropic-dark) bring the exact Claude desktop surfaces to Chrome's tabs, toolbar, address bar, and New Tab page: sidebar `#fafafa` / `#1f1f1f` frame, page `#ffffff` / `#191919` toolbar and active tab, and `#f9f9f9` / `#0b0b0b` ground for inactive tabs and the omnibox. Chrome’s theme manifest accepts one fixed palette, so each file is installed separately. [Chrome theme manifest](https://developer.chrome.com/docs/extensions/develop/ui/themes)

1. Open `chrome://extensions` and enable **Developer mode**.
2. Click **Load unpacked** and select `themes/anthropic/chrome/anthropic-light` or `themes/anthropic/chrome/anthropic-dark` in your dotfiles checkout.

To switch variants, repeat **Load unpacked** with the other folder. To restore Chrome’s default theme, use **Settings → Appearance → Reset to default**. [Chrome’s local loading instructions](https://developer.chrome.com/docs/extensions/get-started/tutorial/hello-world#load-unpacked)
