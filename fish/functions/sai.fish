function sai --description "Run Claude Code against the Snapp AI Anthropic gateway"
    set -l keyfile ~/.config/sai/sai.key
    if not test -r $keyfile
        echo "sai: missing API key file $keyfile" >&2
        return 1
    end

    set -lx ANTHROPIC_BASE_URL https://ai.snapp.tech/anthropic
    set -lx ANTHROPIC_AUTH_TOKEN (string trim -- (cat $keyfile))
    set -lx ANTHROPIC_API_KEY ""

    claude $argv
end
