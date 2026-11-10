function sai --description "Run Claude Code against the Snapp AI Anthropic gateway"
    # ---- config (edit here) -------------------------------------------------
    set -l keyfile ~/.config/sai/sai.key
    set -l m_opus surplus/kimi-k3.1-pro # "opus" and "fable" tiers
    set -l m_sonnet surplus/deepseek-v4-pro # default + "sonnet" tier
    set -l m_haiku surplus/deepseek-v4.1-flash-1017 # "haiku" tier + background calls
    # -------------------------------------------------------------------------

    if not test -r $keyfile
        echo "sai: missing API key file $keyfile" >&2
        return 1
    end

    set -lx ANTHROPIC_BASE_URL https://ai.snapp.tech/anthropic
    set -lx ANTHROPIC_AUTH_TOKEN (string trim -- (cat $keyfile))
    set -lx ANTHROPIC_API_KEY ""
    set -lx ANTHROPIC_MODEL $m_sonnet
    set -lx ANTHROPIC_SMALL_FAST_MODEL $m_haiku
    set -lx ANTHROPIC_DEFAULT_SONNET_MODEL $m_sonnet
    set -lx ANTHROPIC_DEFAULT_HAIKU_MODEL $m_haiku
    set -lx ANTHROPIC_DEFAULT_OPUS_MODEL $m_opus
    set -lx ANTHROPIC_DEFAULT_FABLE_MODEL $m_opus
    set -lx CLAUDE_CODE_DISABLE_EXPERIMENTAL_BETAS 1

    claude $argv
end
