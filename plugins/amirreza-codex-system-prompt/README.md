# amirreza-codex-system-prompt

Gives GPT models a Codex-style system prompt while keeping DeepSeek Harness's tool contract.

When the step's model is on the `openai-codex` provider or its id looks like `gpt-*`, this plugin replaces the harness identity and deployment persona with `prompt.md`. Tool sections, the generated PTC SDK, runtime context, and policy sections are left untouched. Other models keep the stock DSH prompt.

The prompt is evaluated for every assembly, so changing the model mid-session switches the prompt on the next step. That replaces the system message once for the new route.

The prompt is the latest general GPT prompt in the [OpenAI Codex repository](https://github.com/openai/codex/blob/main/codex-rs/core/gpt_5_2_prompt.md) (source blob `8aa188f5e1c507291f329033a94c7a38b9f3c7b8`, Apache-2.0). Only the harness-specific parts are adapted: the opener names DSH, the plan and edit tools use the SDK's `todo_write`, `edit`, and `write` bindings, and the Codex CLI tool-guidelines section is replaced by the DSH tool contract. Everything else keeps the upstream wording.

Edit `prompt.md` to change it; `{{model}}` is replaced with the selected model id and the text is not otherwise interpolated.
