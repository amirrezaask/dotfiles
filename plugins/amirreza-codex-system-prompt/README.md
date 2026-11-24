# amirreza-codex-system-prompt

Gives GPT models a Codex-style system prompt while keeping DeepSeek Harness's tool contract.

When the step's model is on the `openai-codex` provider or its id looks like `gpt-*`, this plugin replaces the harness identity and deployment persona with `prompt.md`. Tool sections, the generated PTC SDK, runtime context, and policy sections are left untouched. Other models keep the stock DSH prompt.

The prompt is evaluated for every assembly, so changing the model mid-session switches the prompt on the next step. That replaces the system message once for the new route.

The prompt text is adapted from OpenAI Codex's `gpt_5_2_prompt.md` (Apache-2.0), with the Codex CLI tool instructions removed and DSH tools named instead. Edit `prompt.md` to change it; `{{model}}` is replaced with the selected model id and the text is not otherwise interpolated.
