# ---- Tab title --------------------------------------------------------
# `dotfiles` at the prompt, `dotfiles: nvim` while a command runs. Nu's own
# OSC 2 title is the full path, so it is turned off in favour of these hooks.
$env.config.shell_integration.osc2 = false

def nu-title [command: string = ""] {
    let folder = if $env.PWD == $nu.home-dir { "~" } else { $env.PWD | path basename }
    let program = ($command | str trim | split row " " | first | str replace --regex '^\^' '')
    if ($program | is-empty) { $folder } else { $"($folder): ($program)" }
}

def nu-set-title [title: string] {
    print --no-newline $"\e]2;($title)\a"
}

$env.config.hooks.pre_prompt ++= [{|| nu-set-title (nu-title) }]
$env.config.hooks.pre_execution ++= [{|| nu-set-title (nu-title (commandline)) }]
