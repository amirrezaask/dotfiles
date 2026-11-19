use std/assert

# A fake executable records each step; no real commits or pushes occur here.
let scratch = (mktemp --directory)
try {
    let fake_bin = ($scratch | path join bin)
    mkdir $fake_bin
    let fake_git = ($fake_bin | path join git)
    '#!/bin/sh
printf "%s\n" "$*" >> "$NU_TEST_GIT_LOG"
if [ "$1" = "$NU_TEST_GIT_FAILURE" ]; then
    exit 23
fi
if [ "$1" = "symbolic-ref" ]; then
    printf "%s\n" "feature/test"
fi
' | save $fake_git
    ^chmod +x $fake_git
    do {
        $env.PATH = ($env.PATH | prepend $fake_bin)
        $env.NU_TEST_GIT_LOG = ($scratch | path join git.log)
        let run = {|command, failure|
            "" | save --force $env.NU_TEST_GIT_LOG
            $env.NU_TEST_GIT_FAILURE = $failure
            let failed = (try { do $command; false } catch { true })
            {failed: $failed, calls: (open --raw $env.NU_TEST_GIT_LOG | lines)}
        }
        for scenario in [
            {failure: symbolic-ref, count: 1, last: "symbolic-ref --short HEAD"}
            {failure: add, count: 2, last: "add ."}
            {failure: commit, count: 3, last: "commit -m wip"}
            {failure: push, count: 4, last: "push origin feature/test"}
            {failure: "", count: 4, last: "push origin feature/test"}
        ] {
            let result = (do $run {|| wip } $scenario.failure)
            assert equal $result.failed ($scenario.failure != "")
            assert equal ($result.calls | length) $scenario.count
            assert equal ($result.calls | last) $scenario.last
        }
        print "PASS: wip aborts on branch/staging/commit/push failures; successful sequence"

        let result = (do $run {|| nah } "")
        assert equal $result.calls ["restore --staged ." "restore ." "clean -fd"]
        let result = (do $run {|| nah } restore)
        assert $result.failed
        assert equal $result.calls ["restore --staged ."]
        let result = (do $run {|| gpsup } "")
        assert equal $result.calls ["symbolic-ref --short HEAD" "push --set-upstream origin feature/test"]
        let result = (do $run {|| gpsup } symbolic-ref)
        assert $result.failed
        assert equal ($result.calls | length) 1
        print "PASS: nah stops at the first failing step; gpsup pushes the current branch"
    }
} catch {|err|
    rm --recursive --permanent $scratch
    error make {msg: $err.msg}
}
rm --recursive --permanent $scratch
