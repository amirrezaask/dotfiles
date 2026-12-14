# Codex usage

Shows percentages remaining for the usage windows reported by your ChatGPT Codex subscription, separately from the composer’s context meter. Click a percentage under the composer to open its reset-time popover. Click outside or press Escape to dismiss it. The indicator is hidden unless the selected session’s model is available through the `openai-codex` provider. OpenAI API-key models and other providers do not show the indicator.

## Credentials and refresh

The plugin reads `$CODEX_HOME/auth.json` (default `~/.codex/auth.json`) on every check and never starts a Codex CLI process. When the access token is missing, expired, or within a minute of expiry — or when ChatGPT answers `401` — it redeems the stored refresh token at `https://auth.openai.com/oauth/token` using Codex’s OAuth client. Rotated tokens are written back atomically with private file permissions, preserving unrelated fields such as `oauth_provenance` and `login_owner_id`. A lock file and a re-read of `auth.json` before refreshing keep the plugin and Codex itself from racing each other’s rotation.

If you sign in again, the next check picks up the new login without restarting Harness. If the refresh token is rejected (`invalid_grant`, `refresh_token_reused`, or another `400`/`401`/`403`), the badge asks you to run `codex login`; transient network and server failures are retried automatically. No API key or separate plugin login is required.

## Quota lookup

The Host queries `https://chatgpt.com/backend-api/wham/usage` with the access token and ChatGPT account id. Harness receives only quota percentages, window lengths, reset times, and status; tokens stay in the Host process and `auth.json`. The authenticated Harness owner can read these figures from any connected Harness client. The plugin checks about once a minute and pauses polling while the page is hidden. It does not initiate model requests.

When ChatGPT’s usage endpoint is unreachable, the Host falls back to the most recent rate-limit snapshot recorded by Codex CLI in `$CODEX_HOME/sessions` or `$CODEX_HOME/archived_sessions`. That fallback is shown with its original check time and the stale warning; it never masquerades as a fresh reading.

## Install

Install this local directory from **Plugins → Add plugin** in DeepSeek Harness. This bundle targets DeepSeek Harness Desktop 0.3.x and uses an existing ChatGPT sign-in in the local Codex CLI. If it says to sign in, run `codex login` from a terminal with Codex installed.
