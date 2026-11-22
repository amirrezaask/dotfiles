use std/assert

let original_directory = $env.PWD
let scratch = (mktemp --directory)
try {
    # Real Git fixtures exercise unborn branches, subdirectories, and detached HEAD.
    let repository = ($scratch | path join repository)
    do {
        $env.GIT_CONFIG_GLOBAL = "/dev/null"
        $env.GIT_CONFIG_NOSYSTEM = "1"
        ^git -c init.defaultBranch=feature/prompt init --quiet $repository
        assert equal $env.LAST_EXIT_CODE 0
        cd $repository
        assert equal (nu-git-branch) feature/prompt
        $env.LAST_EXIT_CODE = 17
        let prompt = (do $env.PROMPT_COMMAND | ansi strip)
        assert ($prompt | str contains "\u{f126} feature/prompt  ✘ 17  \u{f017} ")
        assert equal $env.LAST_EXIT_CODE 17
        mkdir nested
        cd nested
        assert equal (nu-git-branch) feature/prompt
        cd $repository
        ^git -c user.name="Nu Tests" -c user.email="nu-tests@example.invalid" -c commit.gpgsign=false commit --allow-empty --quiet -m fixture
        assert equal $env.LAST_EXIT_CODE 0
        "a" | save staged.txt
        ^git add staged.txt
        "b" | save untracked.txt
        assert equal (nu-prompt-git | ansi strip) "  \u{f126} feature/prompt +1"
        ^git -c user.name="Nu Tests" -c user.email="nu-tests@example.invalid" -c commit.gpgsign=false commit --quiet -m staged
        assert equal $env.LAST_EXIT_CODE 0
        "changed" | save --force staged.txt
        assert equal (nu-prompt-git | ansi strip) "  \u{f126} feature/prompt !1"
        ^git restore staged.txt
        rm untracked.txt
        ^git checkout --detach --quiet
        assert equal $env.LAST_EXIT_CODE 0
        assert equal (nu-git-branch) ""
        assert not (do $env.PROMPT_COMMAND | ansi strip | str contains "feature/prompt")
        assert (nu-prompt-git | ansi strip | str contains $"@(^git rev-parse --short=7 HEAD | str trim)")
        cd $scratch
        assert equal (nu-git-branch) ""
        assert not (do $env.PROMPT_COMMAND | ansi strip | str contains "\u{f126}")
    }

    # Outside a repository the prompt must not start git at all.
    let fake_bin = ($scratch | path join bin)
    mkdir $fake_bin
    let log = ($scratch | path join git.log)
    $'#!/bin/sh
echo "$*" >> ($log)
' | save ($fake_bin | path join git)
    ^chmod +x ($fake_bin | path join git)
    do {
        $env.PATH = ($env.PATH | prepend $fake_bin)
        cd $scratch
        assert not (nu-in-git-repo)
        do $env.PROMPT_COMMAND | ignore
        assert not ($log | path exists)
        cd ($repository | path join nested)
        assert (nu-in-git-repo)
        do $env.PROMPT_COMMAND | ignore
        assert ($log | path exists)
    }

    assert equal (nu-prompt-duration 1999) ""
    assert equal (nu-prompt-duration 4250 | ansi strip) "\u{f252} 4.3s"
    assert equal (nu-prompt-duration 125000 | ansi strip) "\u{f252} 2m5s"
    assert equal $env.PROMPT_COMMAND_RIGHT ""
    print "PASS: branch prompt, status counts, nested directories, detached HEAD, non-repository, no git outside repos, exit status, duration"
} catch {|err|
    cd $original_directory
    rm --recursive --permanent $scratch
    error make {msg: $err.msg}
}
cd $original_directory
rm --recursive --permanent $scratch
