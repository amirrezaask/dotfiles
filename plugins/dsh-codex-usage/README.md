# Codex usage

Shows percentages remaining for the usage windows reported by your ChatGPT Codex subscription, separately from the composer’s context meter. Click a percentage under the composer to open its reset-time popover. Click outside or press Escape to dismiss it. The indicator is hidden unless the selected session’s model is available through the `openai-codex` provider. OpenAI API-key models and other providers do not show the indicator. The quota comes from the local Codex CLI sign-in, so use the same ChatGPT account in Codex and Harness.

Install this local directory from **Plugins → Add plugin** in DeepSeek Harness. This bundle targets Desktop DeepSeek Harness 0.2.2-rc.5 and uses an existing ChatGPT sign-in in the local Codex CLI. It checks the shell PATH and common macOS Codex and ChatGPT app locations. If it says to sign in, run `codex login` from a terminal with Codex installed. No API key or separate plugin login is required.

The plugin checks about once a minute. It does not initiate model requests. Codex handles authentication itself; Harness receives only quota percentages, window lengths, reset times, and status. The authenticated Harness owner can read these figures from any connected Harness client. For a fresh read after signing in, wait for the next automatic check.
