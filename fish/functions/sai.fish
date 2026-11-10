function sai --description "Run Claude Code against the Snapp AI Anthropic gateway"
    # ---- config (edit here) -------------------------------------------------
    set -l keyfile ~/.config/sai/sai.key
    set -l m_main surplus/claude-sonnet-5.5 # default + "sonnet" and "haiku" tiers (gateway has no haiku)
    set -l m_opus surplus/claude-opus-5.5
    set -l m_fable surplus/claude-fable-5.1
    # -------------------------------------------------------------------------

    if not test -r $keyfile
        echo "sai: missing API key file $keyfile" >&2
        return 1
    end

    set -lx ANTHROPIC_BASE_URL https://ai.snapp.tech/anthropic
    set -lx ANTHROPIC_AUTH_TOKEN (string trim -- (cat $keyfile))
    set -lx ANTHROPIC_API_KEY ""
    set -lx ANTHROPIC_MODEL $m_main
    set -lx ANTHROPIC_SMALL_FAST_MODEL $m_main
    set -lx ANTHROPIC_DEFAULT_SONNET_MODEL $m_main
    set -lx ANTHROPIC_DEFAULT_HAIKU_MODEL $m_main
    set -lx ANTHROPIC_DEFAULT_OPUS_MODEL $m_opus
    set -lx ANTHROPIC_DEFAULT_FABLE_MODEL $m_fable

    claude $argv
end
