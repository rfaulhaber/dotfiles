#!/usr/bin/env nu
# Exercises pool selection in random-wallpaper.nu against a throwaway pool, so
# nothing here touches a desktop or the network.
#
#   nu bin/tests/random-wallpaper.nu
use std/assert

let script = ($env.CURRENT_FILE | path dirname | path dirname | path join random-wallpaper.nu)

# Sourcing defines `main` without running it, so each expression sees the
# script's private helpers.
def call [expr: string]: nothing -> any {
  ^nu -c $"source '($script)'; ($expr) | to nuon" | from nuon
}

let dir = (mktemp -d)
let pool = ($dir | path join pool)
let log = ($dir | path join log.json)
mkdir $pool ($pool | path join .stfolder)
"[]" | save $log

print "pick_wallpapers skips Syncthing conflict copies and in-flight transfers"
for name in [
  a.jpg
  a.sync-conflict-20261212-101010-ABCDEFG.jpg
  b.sync-conflict-20261212-101010-ABCDEFG.JPG
  .syncthing.c.jpg.tmp
] {
  "" | save ($pool | path join $name)
}
let picked = (call $"pick_wallpapers '($pool)' 10 '($log)'" | each { path basename } | sort)
rm -r $dir
assert equal $picked [a.jpg]

print "ok"
