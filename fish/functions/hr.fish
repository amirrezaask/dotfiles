function __hr_health --description "Print the proxy /health JSON, or nothing if it is down"
    curl -fsS --noproxy '*' -m 1 http://127.0.0.1:$argv[1]/health 2>/dev/null
end

function __hr_stop --description "Stop the hormouz proxy listening on the given port"
    set -l pid (string match -rg '"pid":(\d+)' -- (__hr_health $argv[1]))
    test -n "$pid"; and kill $pid 2>/dev/null
    for i in (seq 30)
        test -z "$(__hr_health $argv[1])"; and return 0
        sleep 0.1
    end
    return 1
end

function hr --description "Claude Code on the Hormouz API via the local Anthropic<->OpenAI proxy"
    # ---- config (edit here) -------------------------------------------------
    set -l port 4142
    set -l proxy ~/.config/hormouz/proxy.mts
    set -l keyfile ~/.config/opencode/hormouz.key
    set -l log ~/.cache/hormouz/proxy.log

    set -l m_main deepseek/deepseek-v4.1-flash-1017 # default + "sonnet" tier
    set -l m_big moonshotai/kimi-k3.1-pro # "opus" and "fable" tiers
    set -l m_small z-ai/glm-5.3-flash # "haiku" tier + background calls
    set -l m_extra qwen/qwen3.8-max-0902 # extra entry in /model
    # -------------------------------------------------------------------------

    # proxy management: hr --proxy-{status,stop,restart,log}
    if set -q argv[1]
        switch $argv[1]
            case --proxy-status
                set -l h (__hr_health $port)
                test -n "$h"; and echo $h; or echo "hormouz proxy: down"
                return 0
            case --proxy-stop
                __hr_stop $port; and echo "hormouz proxy: stopped"; or echo "hormouz proxy: not running"
                return 0
            case --proxy-log
                tail -f $log
                return 0
            case --proxy-restart
                __hr_stop $port
                set -e argv[1]
        end
    end

    if not test -r $keyfile
        echo "hr: missing API key file $keyfile" >&2
        return 1
    end
    set -l key (string trim -- (cat $keyfile))

    # 1. is the proxy up (and not older than its script)?
    set -l health (__hr_health $port)
    if test -n "$health"
        set -l started (string match -rg '"started":(\d+)' -- $health)
        set -l modified (command stat -c %Y -- "$proxy" 2>/dev/null; or command stat -f %m "$proxy" 2>/dev/null)
        if test -n "$modified"; and test -n "$started"; and test "$modified" -gt "$started"
            echo "hr: proxy script changed, restarting it" >&2
            __hr_stop $port
            set health ""
        end
    end

    # 2. start it if not
    if test -z "$health"
        mkdir -p (dirname $log)
        env HORMOUZ_PORT=$port node $proxy >>$log 2>&1 &
        disown
        for i in (seq 50)
            sleep 0.1
            set health (__hr_health $port)
            test -n "$health"; and break
        end
        if test -z "$health"
            echo "hr: proxy failed to start, last log lines:" >&2
            tail -n 15 $log >&2
            return 1
        end
        echo "hr: started hormouz proxy on :$port (log: $log)" >&2
    end

    # 3. Claude Code, pointed at the proxy
    set -lx ANTHROPIC_BASE_URL http://127.0.0.1:$port
    set -lx ANTHROPIC_AUTH_TOKEN $key
    set -lx ANTHROPIC_API_KEY ""
    set -lx ANTHROPIC_MODEL $m_main
    set -lx ANTHROPIC_SMALL_FAST_MODEL $m_small
    set -lx ANTHROPIC_DEFAULT_SONNET_MODEL $m_main
    set -lx ANTHROPIC_DEFAULT_OPUS_MODEL $m_big
    set -lx ANTHROPIC_DEFAULT_FABLE_MODEL $m_big
    set -lx ANTHROPIC_DEFAULT_HAIKU_MODEL $m_small
    set -lx ANTHROPIC_CUSTOM_MODEL_OPTION $m_extra
    set -lx CLAUDE_CODE_DISABLE_EXPERIMENTAL_BETAS 1
    set -lx NO_PROXY "127.0.0.1,localhost,$NO_PROXY"

    claude $argv
end
