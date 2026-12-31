#!/usr/bin/env nu
# Exercises scheduled-reboot.nu against a throwaway root, with stubs for the
# commands that would ask the running system, so nothing here can reboot it.
#
#   nu bin/tests/scheduled-reboot.nu
use std/assert

let script = ($env.CURRENT_FILE | path dirname | path dirname | path join scheduled-reboot.nu)
let tmp = (mktemp -d)
let real_stat = (which --all stat | where type == external | first | get path)
let base_path = $env.PATH

hide-env --ignore-errors SCHEDULED_REBOOT_ROOT SCHEDULED_REBOOT_CONFIG WOLF_SOCKET

# A booted host running the kernel it has installed, up for three days, with
# every optional check off and nothing going on.
def --env new-case [] {
  let dir = ($tmp | path join (random uuid))
  let root = ($dir | path join root)
  $env.CASE = $dir
  # Built afresh, since a `for` body keeps the environment of earlier cases.
  $env.PATH = ($base_path | prepend ($dir | path join stubs))
  $env.SCHEDULED_REBOOT_ROOT = $root
  $env.SCHEDULED_REBOOT_CONFIG = ($dir | path join config.json)

  mkdir ($dir | path join stubs)
  for path in [store proc/1/fd mnt/media/movies run/booted nix/var/nix/profiles/next] {
    mkdir ($root | path join $path)
  }
  ^ln -s ($root | path join run booted) ($root | path join run booted-system)
  ^ln -s ($root | path join nix var nix profiles next) ($root | path join nix var nix profiles system)
  for name in [kernel-1 kernel-2 modules-1 modules-2] {
    "" | save ($root | path join store $name)
  }
  for system in [run/booted-system nix/var/nix/profiles/system] {
    link $system kernel kernel-1
    link $system kernel-modules modules-1
  }
  uptime 3
  configure {}

  "/run/current-system/systemd/lib/systemd/systemd\n" | save ($dir | path join args)
  "root\n" | save ($dir | path join users)
  stub ps $"case \"$*\" in *user*) cat '($dir)/users' ;; *) cat '($dir)/args' ;; esac"
  stub dig "echo 192.0.2.1"
  stub curl $"echo \"$*\" >> '($dir)/curl-calls'
case \"$*\" in
  */sessions) echo '{\"success\":true,\"sessions\":[]}' ;;
  */lobbies) echo '{\"success\":true,\"lobbies\":[]}' ;;
esac"
  stub zpool "echo '  scan: scrub repaired 0B in 00:10:00 with 0 errors'"
  systemctl-stub "echo inactive; exit 3"
}

def stub [name: string, body: string] {
  let file = ($env.CASE | path join stubs $name)
  $"#!/bin/sh\n($body)\n" | save --force $file
  ^chmod +x $file
}

def systemctl-stub [is_active: string] {
  stub systemctl $"echo \"$*\" >> '($env.CASE)/systemctl-calls'
if [ \"$1\" = is-active ]; then ($is_active); fi"
}

def configure [overrides: record] {
  {
    manual: false
    max_uptime_days: 30
    peer_dns: null
    open_files_under: []
    ci_jobs: false
    nix_builds: false
    backup: false
    scrub: false
    wolf: false
  } | merge $overrides | to json | save --force $env.SCHEDULED_REBOOT_CONFIG
}

def under-root [path: string]: nothing -> string { $"($env.SCHEDULED_REBOOT_ROOT)($path)" }

def link [system: string, name: string, target: string] {
  ^ln -sfn (under-root $"/store/($target)") (under-root $"/($system)/($name)")
}

def new-kernel [] { link nix/var/nix/profiles/system kernel kernel-2 }

def uptime [days: float] {
  $"($days * 86400) 1234.56\n" | save --force (under-root /proc/uptime)
}

def processes [...args: string] { $args | str join "\n" | save --force ($env.CASE | path join args) }

def open-fd [number: int, target: string] { ^ln -s $target (under-root $"/proc/1/fd/($number)") }

def sched [command: string]: nothing -> record {
  # Any other systemctl could reboot the machine running these tests.
  let stubbed = ($env.CASE | path join stubs systemctl)
  assert equal (which systemctl | get --optional 0.path) $stubbed
  ^nu $env.SCRIPT $command | complete
}

def reboots []: nothing -> int {
  let calls = ($env.CASE | path join systemctl-calls)
  if not ($calls | path exists) { return 0 }
  open --raw $calls | lines | where $it == "reboot" | length
}

def assert-output [command: string, expected: string] {
  let result = (sched $command)
  assert equal $result.exit_code 0 $result.stderr
  assert equal ($result.stdout | str trim) $expected $result.stderr
}

def assert-reboots [reason: string] {
  assert-output run $"reboot due \(($reason)), rebooting"
  assert equal (reboots) 1
}

def assert-not-due [] {
  assert-output run "no reboot due"
  assert equal (reboots) 0
}

# Every skip case is due because of a new kernel.
def assert-skipped [reasons: string] {
  new-kernel
  assert-output run $"reboot due \(new kernel installed), skipped: ($reasons)"
  assert equal (reboots) 0
}

def assert-fails [command: string] {
  let result = (sched $command)
  assert not equal $result.exit_code 0 $result.stdout
  assert equal (reboots) 0
}

def metrics []: nothing -> list<string> {
  open --raw (under-root /var/lib/scheduled-reboot/metrics/scheduled_reboot.prom) | lines
}

def task-metrics []: nothing -> list<string> {
  open --raw (under-root /var/lib/scheduled-reboot/metrics/server_tasks.prom) | lines
}

$env.SCRIPT = $script

print "not due"
do {
  new-case
  assert-not-due
}

print "new kernel"
do {
  new-case
  new-kernel
  assert-reboots "new kernel installed"
}

print "new modules only"
do {
  new-case
  link nix/var/nix/profiles/system kernel-modules modules-2
  assert-reboots "new kernel installed"
}

print "long uptime"
do {
  new-case
  uptime 30
  assert-reboots "up for 30 days"
}
do {
  new-case
  uptime 29.9
  assert-not-due
}

print "busy: just booted"
do {
  new-case
  uptime (3599 / 86400)
  assert-skipped "up for less than an hour"
  assert-output check "reboot due (new kernel installed), skipped: up for less than an hour"
  assert-output status ""
  assert equal (metrics | first) 'scheduled_reboot_due{mode="automatic"} 1'
}
do {
  new-case
  uptime (3600 / 86400)
  new-kernel
  assert-reboots "new kernel installed"
}

print "busy: a deploy"
do {
  new-case
  processes "/nix/store/x-nixos-system/bin/switch-to-configuration switch"
  assert-skipped "a deploy is in progress"
}

print "busy: a deploy awaiting confirmation"
do {
  new-case
  processes "/nix/store/x-activatable/activate-rs wait /nix/store/x-nixos-system"
  assert-skipped "a deploy is in progress"
}

print "busy: the other DNS server is silent"
do {
  new-case
  configure {peer_dns: "192.0.2.53"}
  # dig reports its own failures on stdout, address and all.
  stub dig "echo ';; communications error to 192.0.2.53#53: timed out'
echo ';; no servers could be reached'
exit 9"
  assert-skipped "192.0.2.53 is not answering DNS"
}
do {
  new-case
  configure {peer_dns: "192.0.2.53"}
  stub dig "exit 0"
  assert-skipped "192.0.2.53 is not answering DNS"
}

print "busy: a CI job"
do {
  new-case
  configure {ci_jobs: true}
  processes "/nix/store/x-github-runner/lib/Runner.Worker spawnclient 1 2"
  assert-skipped "a CI job is running"
}

print "busy: a Nix build"
do {
  new-case
  configure {nix_builds: true}
  "root\nnixbld1\n" | save --force ($env.CASE | path join users)
  assert-skipped "a Nix build is running"
}

print "busy: a backup"
for state in ["echo activating; exit 3" "echo active"] {
  new-case
  configure {backup: true}
  systemctl-stub $state
  assert-skipped "a backup is running"
}

print "busy: a scrub or resilver"
for kind in [scrub resilver] {
  new-case
  configure {scrub: true}
  stub zpool $"echo '  scan: ($kind) in progress since Wed Dec 30 06:00:00 2026'"
  assert-skipped "a scrub or resilver is running"
}

print "busy: an open file"
do {
  new-case
  configure {open_files_under: [/mnt/media/movies]}
  "" | save (under-root /mnt/media/movies/film.mkv)
  open-fd 3 (under-root /mnt/media/movies/film.mkv)
  assert-skipped "a file under /mnt/media/movies is open"
}

print "busy: a Wolf session or lobby"
for kind in [sessions lobbies] {
  new-case
  configure {wolf: true}
  stub curl $"case \"$*\" in
  */($kind)) echo '{\"success\":true,\"($kind)\":[{\"id\":\"1\"}]}' ;;
  */sessions) echo '{\"success\":true,\"sessions\":[]}' ;;
  */lobbies) echo '{\"success\":true,\"lobbies\":[]}' ;;
esac"
  assert-skipped "a Wolf session is open"
}

print "busy: every reason is listed"
do {
  new-case
  configure {ci_jobs: true, scrub: true}
  processes "Runner.Worker"
  stub zpool "echo '  scan: scrub in progress since Wed Dec 30 06:00:00 2026'"
  assert-skipped "a CI job is running; a scrub or resilver is running"
}

print "idle with every check on"
do {
  new-case
  configure {
    peer_dns: "192.0.2.53"
    open_files_under: [/mnt/media/movies]
    ci_jobs: true
    nix_builds: true
    backup: true
    scrub: true
    wolf: true
  }
  new-kernel
  assert-reboots "new kernel installed"
  let calls = (open --raw ($env.CASE | path join curl-calls))
  assert ($calls | str contains $"--unix-socket (under-root /tmp/sockets/wolf.sock)") $calls
}

print "idle runner"
do {
  new-case
  configure {ci_jobs: true}
  processes "/nix/store/x-github-runner/lib/Runner.Listener run --startuptype service"
  new-kernel
  assert-reboots "new kernel installed"
}

print "a failed backup is not running"
do {
  new-case
  configure {backup: true}
  systemctl-stub "echo failed; exit 3"
  new-kernel
  assert-reboots "new kernel installed"
}

print "only regular files on the same device count as open"
do {
  new-case
  # /proc is a different device from the temporary root.
  ^ln -s /proc (under-root /mnt/other)
  configure {open_files_under: [/mnt/other]}
  "" | save (under-root /mnt/media/movies/film.mkv)
  open-fd 3 (under-root /mnt/media/movies/film.mkv)
  new-kernel
  assert-reboots "new kernel installed"
}
do {
  new-case
  configure {open_files_under: [/mnt/media/movies]}
  open-fd 3 (under-root /mnt/media/movies)
  new-kernel
  assert-reboots "new kernel installed"
}

print "an idle automount is mounted before its device is read"
do {
  new-case
  configure {open_files_under: [/mnt/media/movies]}
  "" | save (under-root /mnt/media/movies/film.mkv)
  open-fd 3 (under-root /mnt/media/movies/film.mkv)
  # stat leaves a final automount point unmounted and reports the autofs device.
  stub stat $"for last; do :; done
case \"$last\" in */.) exec '($real_stat)' \"$@\" ;; *) echo 1 ;; esac"
  assert-skipped "a file under /mnt/media/movies is open"
}

print "checks fail safe: ps"
for body in ["exit 1" "exit 0"] {
  new-case
  configure {ci_jobs: true, nix_builds: true}
  stub ps $body
  assert-skipped "could not check deploy; could not check ci_jobs; could not check nix_builds"
}
do {
  new-case
  configure {nix_builds: true}
  "" | save --force ($env.CASE | path join users)
  assert-skipped "could not check nix_builds"
}

print "checks fail safe: Wolf"
for body in [
  "exit 7"
  "exit 0"
  "echo 'not json'"
  "echo '{\"success\":false,\"sessions\":[],\"lobbies\":[]}'"
  "echo '{\"success\":true}'"
  "echo '{\"success\":true,\"sessions\":null,\"lobbies\":null}'"
] {
  new-case
  configure {wolf: true}
  stub curl $body
  assert-skipped "could not check wolf"
}

print "checks fail safe: a slow dig"
do {
  new-case
  configure {peer_dns: "192.0.2.53"}
  stub dig "exec sleep 60"
  let start = (date now)
  assert-skipped "could not check peer_dns"
  assert ((date now) - $start < 20sec)
}

print "checks fail safe: a missing dig"
do {
  new-case
  configure {peer_dns: "192.0.2.53"}
  stub dig "exit 127"
  assert-skipped "could not check peer_dns"
}

print "checks fail safe: backup state"
for state in ["exit 1" "echo inactive; kill -KILL $$"] {
  new-case
  configure {backup: true}
  systemctl-stub $state
  assert-skipped "could not check backup"
}

print "checks fail safe: zpool"
for body in ["exit 1" "exit 0"] {
  new-case
  configure {scrub: true}
  stub zpool $body
  assert-skipped "could not check scrub"
}

print "checks fail safe: a missing mount"
do {
  new-case
  configure {open_files_under: [/mnt/media/tv]}
  assert-skipped "could not check open_files"
}

print "checks fail safe: a hung mount or scan"
for command in [stat find] {
  new-case
  configure {open_files_under: [/mnt/media/movies]}
  # timeout reports a child killed this way as it does one that ran too long.
  stub $command "kill -KILL $$"
  assert-skipped "could not check open_files"
}

print "checks fail safe: a scan that cannot read a file"
do {
  new-case
  configure {open_files_under: [/mnt/media/movies]}
  stub find "echo \"find: '/proc/1/fd/3': Input/output error\" >&2; exit 1"
  assert-skipped "could not check open_files"
}

print "checks fail safe: a scan that fails without saying why"
do {
  new-case
  configure {open_files_under: [/mnt/media/movies]}
  stub find "exit 1"
  assert-skipped "could not check open_files"
  let result = (sched check)
  assert ($result.stderr | str contains "find exited 1") $result.stderr
}

print "processes that exit during the scan are not errors"
do {
  new-case
  configure {open_files_under: [/mnt/media/movies]}
  stub find "echo \"find: '/proc/2/fd': No such file or directory\" >&2
echo \"find: '/proc/3/fd/4': No such process\" >&2
echo \"find: File system loop detected; the following directory is part of the cycle: '/proc/4/fd/3'\" >&2
exit 1"
  new-kernel
  assert-reboots "new kernel installed"
}

print "check never reboots"
do {
  new-case
  new-kernel
  assert-output check "reboot due (new kernel installed), nothing in the way"
  assert equal (reboots) 0
}

print "check looks for what is in the way when nothing is due"
do {
  new-case
  assert-output check "no reboot due, nothing in the way"
}
do {
  new-case
  configure {ci_jobs: true, scrub: true}
  processes "Runner.Worker"
  stub zpool "echo '  scan: scrub in progress since Wed Dec 30 06:00:00 2026'"
  assert-output check "no reboot due; in the way: a CI job is running; a scrub or resilver is running"
  assert equal (reboots) 0
}

print "run checks nothing when nothing is due"
do {
  new-case
  configure {peer_dns: "192.0.2.53"}
  stub dig $"touch '($env.CASE)/dig-calls'; echo 192.0.2.1"
  assert-not-due
  assert not ($env.CASE | path join dig-calls | path exists)
}

print "tasks: only the enabled ones, and never a reboot"
do {
  new-case
  new-kernel
  assert-output tasks ""
  assert equal (task-metrics) ['server_task_running{task="deploy"} 0']
  assert equal (reboots) 0
}

print "tasks: running, idle and unknown"
do {
  new-case
  configure {manual: true, ci_jobs: true, nix_builds: true, backup: true, scrub: true, wolf: true, peer_dns: "192.0.2.53"}
  processes "Runner.Worker"
  systemctl-stub "echo activating; exit 3"
  stub zpool "exit 1"
  assert-output tasks ""
  assert equal (task-metrics) [
    'server_task_running{task="deploy"} 0'
    'server_task_running{task="CI job"} 1'
    'server_task_running{task="Nix build"} 0'
    'server_task_running{task="backup"} 1'
    'server_task_running{task="scrub or resilver"} -1'
  ]
}

print "manual"
do {
  new-case
  configure {manual: true}
  new-kernel
  assert-fails run
  assert-output check "reboot due (new kernel installed), nothing in the way"
  assert equal (reboots) 0
}

print "due date is kept"
do {
  new-case
  let due_since = (under-root /var/lib/scheduled-reboot/due-since)
  new-kernel
  let before = (date now | format date "%s" | into int)
  assert-output status ""
  let first = (open --raw $due_since | into int)
  assert ($first >= $before and $first <= $before + 60)
  assert equal (metrics) [
    'scheduled_reboot_due{mode="automatic"} 1'
    $'scheduled_reboot_due_since_timestamp_seconds{mode="automatic"} ($first)'
  ]

  "1000000000" | save --force $due_since
  let kept = [
    'scheduled_reboot_due{mode="automatic"} 1'
    'scheduled_reboot_due_since_timestamp_seconds{mode="automatic"} 1000000000'
  ]
  assert-output status ""
  assert equal (metrics) $kept
  # Back up, still on the old kernel.
  uptime 0
  assert-output status ""
  assert equal (metrics) $kept

  link nix/var/nix/profiles/system kernel kernel-1
  assert-output status ""
  assert not ($due_since | path exists)
  assert equal (metrics) ['scheduled_reboot_due{mode="automatic"} 0']
  assert equal (ls (under-root /var/lib/scheduled-reboot/metrics) | length) 1
  assert equal (reboots) 0
}
do {
  new-case
  configure {manual: true}
  assert-output status ""
  assert equal (metrics) ['scheduled_reboot_due{mode="manual"} 0']
}

print "a host rebooted by hand has no due date"
do {
  new-case
  configure {manual: true}
  new-kernel
  let due_since = (under-root /var/lib/scheduled-reboot/due-since)
  mkdir ($due_since | path dirname)
  (date now) - 20day | format date "%s" | save $due_since
  assert-output status ""
  assert equal (metrics) ['scheduled_reboot_due{mode="manual"} 1']
  assert not ($due_since | path exists)

  # Its two weeks start when it is given a schedule.
  configure {}
  let before = (date now | format date "%s" | into int)
  assert-output status ""
  let since = (open --raw $due_since | into int)
  assert ($since >= $before and $since <= $before + 60) $"due since ($since)"
  assert equal (metrics) [
    'scheduled_reboot_due{mode="automatic"} 1'
    $'scheduled_reboot_due_since_timestamp_seconds{mode="automatic"} ($since)'
  ]
}

print "an unreadable due date is replaced"
for junk in ["" "garbage" 0x[00 00 00] 0x[ff fe 00]] {
  new-case
  new-kernel
  let due_since = (under-root /var/lib/scheduled-reboot/due-since)
  mkdir ($due_since | path dirname)
  $junk | save $due_since
  let before = (date now | format date "%s" | into int)
  assert-output status ""
  let since = (open --raw $due_since | into binary | decode utf-8 | into int)
  assert ($since >= $before and $since <= $before + 60) $"($junk | to nuon) was read as ($since)"
  assert equal (metrics) [
    'scheduled_reboot_due{mode="automatic"} 1'
    $'scheduled_reboot_due_since_timestamp_seconds{mode="automatic"} ($since)'
  ]
}

print "missing profile"
do {
  new-case
  rm (under-root /nix/var/nix/profiles/system/kernel)
  assert-fails run
  assert-fails status
  assert not (under-root /var/lib/scheduled-reboot/metrics/scheduled_reboot.prom | path exists)
}
do {
  # A difference in one link doesn't excuse the other being missing.
  new-case
  new-kernel
  rm (under-root /run/booted-system/kernel-modules)
  assert-fails run
}

print "unreadable uptime"
do {
  new-case
  new-kernel
  "" | save --force (under-root /proc/uptime)
  assert-fails run
}

print "needs root on a real system"
if not (is-admin) {
  new-case
  hide-env SCHEDULED_REBOOT_ROOT
  for command in [run check] {
    let result = (sched $command)
    assert not equal $result.exit_code 0 $result.stdout
    assert ($result.stderr | str contains "root") $result.stderr
    assert equal (reboots) 0
  }
}

rm -r $tmp
print "ok"
