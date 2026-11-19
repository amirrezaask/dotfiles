# ---- Git --------------------------------------------------------------
alias g = git
alias gcm = git commit -m
alias gcam = git commit -am
alias gca = git commit -a
alias gc = git commit
alias gco = git checkout
alias gcb = git checkout -b
alias gcd = git clone
alias gd = git diff
alias gdc = git diff --cached
alias gds = git diff --staged
alias gdt = git difftool
alias gl = git pull --tags --prune --ff-only
alias glg = git log
alias ga = git add
alias gp = git push
alias gs = git status
alias gf = git fetch --all --prune -f

# The checked-out branch, or an error when HEAD is detached or outside a repository.
def nu-git-current-branch [] {
    let result = (do { ^git symbolic-ref --short HEAD } | complete)
    let branch = ($result.stdout | str trim)
    if $result.exit_code != 0 or ($branch | is-empty) {
        error make {msg: "Not on a git branch."}
    }
    $branch
}

# Run git steps in order, echoing their output, and stop at the first failure.
def nu-git-steps [steps: list<list<string>>] {
    for args in $steps {
        let step = (do { ^git ...$args } | complete)
        if not ($step.stdout | is-empty) { print --no-newline $step.stdout }
        if not ($step.stderr | is-empty) { print --stderr --no-newline $step.stderr }
        if $step.exit_code != 0 {
            error make {msg: $"git ($args.0) failed with exit code ($step.exit_code)."}
        }
    }
}

def gpsup [] {
    nu-git-steps [[push --set-upstream origin (nu-git-current-branch)]]
}

def nah [] {
    nu-git-steps [[restore --staged .] [restore .] [clean -fd]]
}

def wip [] {
    let branch = (nu-git-current-branch)
    nu-git-steps [[add .] [commit -m wip] [push origin $branch]]
}
