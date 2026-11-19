# ---- Editor -----------------------------------------------------------
alias vim = nvim
alias vi = nvim
alias v = nvim
alias opencode = opencode2

# ---- Files ------------------------------------------------------------
alias l = ls
alias la = ls -la
alias ll = ls -la
alias lsa = ls -la

# Lean tables to match the prompt; show the column footer only when the
# table is taller than the terminal.
$env.config.table.mode = "light"
$env.config.footer_mode = "auto"

# ---- Go / Sublime -----------------------------------------------------
alias gg = go build -v ./...
alias ss = subl .

# ---- Directory shortcuts ---------------------------------------------
alias - = cd -
alias ... = cd ../..
alias .... = cd ../../..
alias ..... = cd ../../../..

# ---- Functions --------------------------------------------------------
def reload [] {
    exec nu
}

def profile [] {
    let startup = (timeit { nu --commands 'exit' })
    print $"Nushell startup: ($startup)"
}
