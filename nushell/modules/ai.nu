# ---- AI agents --------------------------------------------------------
# Ported from fish/functions/sai.fish and hr.fish; keep model ids in sync.

def --wrapped codex-raskarpour [...args] {
    with-env {CODEX_HOME: ($env.HOME | path join .codex_raskarpour)} { ^codex ...$args }
}

def --wrapped codex-amirov [...args] {
    with-env {CODEX_HOME: ($env.HOME | path join .codex_comradeamirov)} { ^codex ...$args }
}

# Run Claude Code against the Snapp AI Anthropic gateway.
def --wrapped sai [...args] {
    # ---- config (edit here) -------------------------------------------------
    let keyfile = ($env.HOME | path join .config sai sai.key)
    let m_opus = "surplus/kimi-k3.1-pro" # "opus" and "fable" tiers
    let m_sonnet = "anthropic/claude-sonnet-5.5" # default + "sonnet" tier
    let m_haiku = "surplus/deepseek-v4.1-flash-1017" # "haiku" tier + background calls
    # -------------------------------------------------------------------------

    if not ($keyfile | path exists) {
        error make {msg: $"sai: missing API key file ($keyfile)"}
    }
    with-env {
        ANTHROPIC_BASE_URL: "https://ai.snapp.tech/anthropic"
        ANTHROPIC_AUTH_TOKEN: (open --raw $keyfile | str trim)
        ANTHROPIC_API_KEY: ""
        ANTHROPIC_MODEL: $m_sonnet
        ANTHROPIC_SMALL_FAST_MODEL: $m_haiku
        ANTHROPIC_DEFAULT_SONNET_MODEL: $m_sonnet
        ANTHROPIC_DEFAULT_HAIKU_MODEL: $m_haiku
        ANTHROPIC_DEFAULT_OPUS_MODEL: $m_opus
        ANTHROPIC_DEFAULT_FABLE_MODEL: $m_opus
        CLAUDE_CODE_DISABLE_EXPERIMENTAL_BETAS: "1"
    } { ^claude ...$args }
}

# The proxy's /health record, or null when it is down.
def nu-hr-health [port: int] {
    let result = (do { ^curl -fsS --noproxy '*' -m 1 $"http://127.0.0.1:($port)/health" } | complete)
    if $result.exit_code == 0 { $result.stdout | from json } else { null }
}

# Stop the proxy on `port`; true once nothing answers there.
def nu-hr-stop [port: int] {
    let health = (nu-hr-health $port)
    if $health != null { do { ^kill $health.pid } | complete | ignore }
    for _ in 1..30 {
        if (nu-hr-health $port) == null { return true }
        sleep 100ms
    }
    false
}

# Claude Code on the Hormouz API via the local Anthropic<->OpenAI proxy.
# Proxy management: hr --proxy-{status,stop,restart,log}
def --wrapped hr [...args] {
    # ---- config (edit here) -------------------------------------------------
    let port = 4142
    let proxy = ($env.HOME | path join .config hormouz proxy.mts)
    let keyfile = ($env.HOME | path join .config opencode hormouz.key)
    let log = ($env.HOME | path join .cache hormouz proxy.log)

    let m_main = "deepseek/deepseek-v4.1-flash-1017" # default + "sonnet" tier
    let m_big = "moonshotai/kimi-k3.1-pro" # "opus" and "fable" tiers
    let m_small = "z-ai/glm-5.3-flash" # "haiku" tier + background calls
    let m_extra = "qwen/qwen3.8-max-0902" # extra entry in /model
    # -------------------------------------------------------------------------

    match ($args | get 0?) {
        "--proxy-status" => {
            let health = (nu-hr-health $port)
            print (if $health == null { "hormouz proxy: down" } else { $health | to json --raw })
            return
        }
        "--proxy-stop" => {
            print (if (nu-hr-stop $port) { "hormouz proxy: stopped" } else { "hormouz proxy: not running" })
            return
        }
        "--proxy-log" => { ^tail -f $log; return }
        "--proxy-restart" => { nu-hr-stop $port | ignore }
        _ => {}
    }
    let args = if ($args | get 0?) == "--proxy-restart" { $args | skip 1 } else { $args }

    if not ($keyfile | path exists) {
        error make {msg: $"hr: missing API key file ($keyfile)"}
    }
    let key = (open --raw $keyfile | str trim)

    # 1. is the proxy up (and not older than its script)?
    mut health = (nu-hr-health $port)
    if $health != null {
        let modified = ((ls $proxy | get 0.modified | into int) // 1_000_000_000)
        if $modified > $health.started {
            print --stderr "hr: proxy script changed, restarting it"
            nu-hr-stop $port | ignore
            $health = null
        }
    }

    # 2. start it if not
    if $health == null {
        mkdir ($log | path dirname)
        ^sh -c 'HORMOUZ_PORT="$1" nohup node "$2" >>"$3" 2>&1 &' sh $port $proxy $log
        for _ in 1..50 {
            sleep 100ms
            $health = (nu-hr-health $port)
            if $health != null { break }
        }
        if $health == null {
            print --stderr "hr: proxy failed to start, last log lines:"
            ^tail -n 15 $log
            error make {msg: "hr: proxy failed to start"}
        }
        print --stderr $"hr: started hormouz proxy on :($port) \(log: ($log)\)"
    }

    # 3. Claude Code, pointed at the proxy
    with-env {
        ANTHROPIC_BASE_URL: $"http://127.0.0.1:($port)"
        ANTHROPIC_AUTH_TOKEN: $key
        ANTHROPIC_API_KEY: ""
        ANTHROPIC_MODEL: $m_main
        ANTHROPIC_SMALL_FAST_MODEL: $m_small
        ANTHROPIC_DEFAULT_SONNET_MODEL: $m_main
        ANTHROPIC_DEFAULT_OPUS_MODEL: $m_big
        ANTHROPIC_DEFAULT_FABLE_MODEL: $m_big
        ANTHROPIC_DEFAULT_HAIKU_MODEL: $m_small
        ANTHROPIC_CUSTOM_MODEL_OPTION: $m_extra
        CLAUDE_CODE_DISABLE_EXPERIMENTAL_BETAS: "1"
        NO_PROXY: $"127.0.0.1,localhost,($env.NO_PROXY? | default '')"
    } { ^claude ...$args }
}
