use std/assert

# Fake claude/codex executables print what they were launched with.
let scratch = (mktemp --directory)
try {
    let fake_bin = ($scratch | path join bin)
    mkdir $fake_bin
    for name in [claude codex] {
        '#!/bin/sh
printf "%s\n" "args=$*" "base=$ANTHROPIC_BASE_URL" "token=$ANTHROPIC_AUTH_TOKEN" "key=[$ANTHROPIC_API_KEY]" "model=$ANTHROPIC_MODEL" "opus=$ANTHROPIC_DEFAULT_OPUS_MODEL" "codex=$CODEX_HOME"
' | save ($fake_bin | path join $name)
        ^chmod +x ($fake_bin | path join $name)
    }
    do {
        $env.PATH = ($env.PATH | prepend $fake_bin)
        $env.HOME = $scratch
        $env.ANTHROPIC_API_KEY = "must-be-cleared"

        assert (try { sai; false } catch {|err| $err.msg | str contains "missing API key file" })
        assert (try { hr; false } catch {|err| $err.msg | str contains "missing API key file" })

        mkdir ($scratch | path join .config sai)
        "secret-token\n" | save ($scratch | path join .config sai sai.key)
        let output = (sai -p "hello world" --model x | lines)
        assert equal $output [
            "args=-p hello world --model x"
            "base=https://ai.snapp.tech/anthropic"
            "token=secret-token"
            "key=[]"
            "model=surplus/deepseek-v4-pro"
            "opus=surplus/kimi-k3.1-pro"
            "codex="
        ]
        assert equal $env.ANTHROPIC_API_KEY "must-be-cleared"

        assert equal (codex-amirov exec | lines | last) $"codex=($scratch)/.codex_comradeamirov"
        assert equal (codex-raskarpour | lines | last) $"codex=($scratch)/.codex_raskarpour"
    }
    print "PASS: sai/hr key checks, sai gateway environment and arguments, codex homes"
} catch {|err|
    rm --recursive --permanent $scratch
    error make {msg: $err.msg}
}
rm --recursive --permanent $scratch
