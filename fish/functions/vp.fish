# The vendor script supplies the session-aware `vp env use` wrapper and
# completions. Autoload it on first use instead of running vp at shell startup.
if test -n "$VP_HOME"; and test -r "$VP_HOME/env.fish"; and command -q vp
    source "$VP_HOME/env.fish"
end
if not functions -q vp
    function vp
        command vp $argv
    end
end
