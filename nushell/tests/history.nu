use std/assert
let entries = [
    {command: "git status", cwd: "/a"}
    {command: "legacy command"}
    {command: "cargo test", cwd: "/b"}
    {command: "git log", cwd: "/a"}
    {command: "git status", cwd: "/a"}
]
assert equal (nu-history-suggestions $entries "" --cwd /a) [
    {value: "git status"}
    {value: "git log"}
]
assert equal (nu-history-suggestions $entries "GIT" --cwd /a | length) 2
assert equal (nu-history-suggestions $entries "cargo" --cwd /a) []
assert equal (nu-history-suggestions $entries "cargo") [{value: "cargo test"}]
assert equal (nu-history-suggestions $entries "legacy") [{value: "legacy command"}]
assert equal (nu-history-suggestions [] "") []
let large_history = (
    [{command: "old matching command", cwd: "/a"}]
    | append (0..1100 | each {|i| {command: $"recent ($i)", cwd: "/a"}})
)
assert equal (nu-history-suggestions $large_history "" | length) 1000
assert equal (nu-history-suggestions $large_history "old matching") [
    {value: "old matching command"}
]
assert equal ($env.config.menus | where name == global_history_menu | length) 1
assert equal ($env.config.keybindings | where name == global_history | first | get modifier) control_alt
for name in [history_menu global_history_menu] {
    let menu = ($env.config.menus | where name == $name | last)
    let results = (do $menu.source NU_TEST_MISSING_QUERY_7b3e)
    assert equal $results []
}
print "PASS: directory/global history, recency, deduplication, matching before limit"
