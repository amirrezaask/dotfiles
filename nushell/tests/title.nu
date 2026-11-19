use std/assert

assert equal $env.config.shell_integration.osc2 false
do {
    cd $nu.home-dir
    assert equal (nu-title) "~"
    cd /usr/local
    assert equal (nu-title) local
    assert equal (nu-title "  ^nvim config.nu") "local: nvim"
    assert equal (nu-title "   ") local
}
print "PASS: tab title shows the folder and the running program"
