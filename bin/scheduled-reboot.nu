#!/usr/bin/env nu

# Reboots a server when a reboot is due and nothing is running that it would
# interrupt. `run` does that, `check` prints the decision and what is in the way
# without rebooting, `status` writes the metrics node_exporter publishes, and
# `tasks` does the same for the work a reboot would interrupt.
# The settings are in the JSON file named by $env.SCHEDULED_REBOOT_CONFIG, and
# $env.SCHEDULED_REBOOT_ROOT prefixes every path read or written.

def fail [message: string] {
    print -e $"scheduled-reboot: ($message)"
    exit 1
}

def rooted [path: string]: nothing -> string {
    $"($env.SCHEDULED_REBOOT_ROOT? | default '')($path)"
}

def load-settings []: nothing -> record {
    open --raw $env.SCHEDULED_REBOOT_CONFIG | from json
}

def kernel-of [system: string]: nothing -> list<string> {
    [kernel kernel-modules] | each {|name| rooted $"($system)/($name)" | path expand --strict }
}

def uptime-seconds []: nothing -> float {
    open --raw (rooted /proc/uptime) | split row " " | first | into float
}

# Why a reboot is due, or null.
def due-reason [max_uptime_days: int]: nothing -> any {
    # Everything is read before anything decides, so that whatever can't be read
    # is always an error.
    let booted = kernel-of /run/booted-system
    let installed = kernel-of /nix/var/nix/profiles/system
    let days = (uptime-seconds) / 86400

    if $booted != $installed {
        "new kernel installed"
    } else if $days >= $max_uptime_days {
        $"up for ($days | math floor) days"
    }
}

# A process stuck on a dead NFS mount only responds to a kill. A nonzero exit
# can still be an answer, so only a command that never finished is an error here:
# timeout's own statuses are 124 and up, and a signal's is negative.
def probe [command: list<string>]: nothing -> record {
    let result = ^timeout --signal=KILL 15 ...$command | complete
    if $result.exit_code < 0 or $result.exit_code >= 124 {
        error make {msg: $"($command.0) did not finish: ($result.stderr | str trim)"}
    }
    $result
}

def read-output [command: list<string>]: nothing -> string {
    let result = probe $command
    if $result.exit_code != 0 {
        error make {msg: $"($command.0) failed: ($result.stderr | str trim)"}
    }
    $result.stdout
}

def ps-lines [column: string]: nothing -> list<string> {
    # ps otherwise cuts lines to $env.COLUMNS, which can hide what is matched.
    let lines = read-output [ps -ww -eo $column] | lines
    # ps always lists at least itself.
    if ($lines | is-empty) {
        error make {msg: "ps listed no processes"}
    }
    $lines
}

def deploy []: nothing -> any {
    if (ps-lines "args=" | any { $in =~ 'activate-rs|switch-to-configuration' }) {
        "a deploy is in progress"
    }
}

# pallas and hecate have no battery-backed clock, so NTP's correction at boot can
# carry the clock past a slot missed while they were off, and the timer then
# fires.
def recent-boot []: nothing -> any {
    if (uptime-seconds) < 3600 { "up for less than an hour" }
}

def peer-dns [ip: string]: nothing -> any {
    let result = probe [dig $"@($ip)" "+short" "+time=2" "+tries=1" google.com A]
    # A failed query reports the server's address on stdout too, so only a line
    # that is nothing but an address is an answer.
    if not ($result.stdout | lines | any { $in =~ '^\d+(\.\d+){3}$' }) {
        $"($ip) is not answering DNS"
    }
}

def ci-jobs []: nothing -> any {
    if (ps-lines "args=" | any { $in =~ 'Runner\.Worker' }) { "a CI job is running" }
}

def nix-builds []: nothing -> any {
    if (ps-lines "user:32=" | any { $in starts-with "nixbld" }) {
        "a Nix build is running"
    }
}

def backup []: nothing -> any {
    # is-active exits nonzero for states that aren't active, including the
    # "activating" of a running oneshot, so only the printed state counts.
    let state = (probe [systemctl is-active offsite-backup.service]).stdout | str trim
    if ($state | is-empty) {
        error make {msg: "systemctl printed no state"}
    }
    if $state not-in [inactive failed] { "a backup is running" }
}

def scrub []: nothing -> any {
    let status = read-output [zpool status]
    if ($status | str trim | is-empty) {
        error make {msg: "zpool printed no status"}
    }
    if $status =~ '(scrub|resilver) in progress' { "a scrub or resilver is running" }
}

# Devices are compared rather than paths because containers see the same files
# under other paths.
def open-files [paths: list<string>]: nothing -> any {
    # The trailing "/." mounts an idle automount, whose autofs device stat would
    # otherwise report while a container still has the share mounted.
    # --cached=never makes a dead NFS server hang here rather than answer from
    # the cache.
    let shares = $paths | each {|path|
        let device = read-output [stat "--cached=never" -L -c "%d" $"(rooted $path)/."] | str trim
        {path: $path, device: $device}
    }

    let fd_dirs = glob (rooted "/proc/[0-9]*/fd")
    # find would search the working directory if given nowhere to start.
    if ($fd_dirs | is-empty) {
        error make {msg: "no processes found"}
    }
    let scan = with-env {LC_ALL: "C"} {
        probe [find -L ...$fd_dirs -maxdepth "1" -type f -printf '%D\n']
    }
    # Processes come and go during the scan, and one holding its own fd directory
    # open reads as a loop. Any other complaint means a file went unexamined.
    let harmless = ': No such (file or directory|process)$|File system loop detected'
    let unexplained = $scan.stderr | lines | where $it !~ $harmless
    # A failure that names nothing could have skipped anything.
    if $scan.exit_code != 0 and (($scan.stderr | is-empty) or ($unexplained | is-not-empty)) {
        let complaint = $unexplained | get --optional 0 | default "no error message"
        error make {msg: $"find exited ($scan.exit_code): ($complaint)"}
    }

    let devices = $scan.stdout | lines | uniq
    let busy = $shares | where device in $devices
    if ($busy | is-not-empty) { $"a file under ($busy.0.path) is open" }
}

def wolf []: nothing -> any {
    let socket = rooted ($env.WOLF_SOCKET? | default "/tmp/sockets/wolf.sock")
    let occupied = [sessions lobbies] | each {|kind|
        let url = $"http://localhost/api/v1/($kind)"
        let response = read-output [curl --silent --show-error --max-time "10" --unix-socket $socket $url] | from json
        if $response.success != true {
            error make {msg: "Wolf refused the request"}
        }
        let entries = $response | get $kind
        # Anything but a list says nothing about who is connected.
        if ($entries | describe) !~ '^(list|table)' {
            error make {msg: $"Wolf listed no ($kind)"}
        }
        $entries | is-not-empty
    }
    if ($occupied | any { $in }) { "a Wolf session is open" }
}

# `task` names the checks that look for work the host is doing on its own.
def checks [settings: record]: nothing -> table {
    [
        [name, enabled, task, check];
        [deploy, true, "deploy", { deploy }]
        [uptime, true, null, { recent-boot }]
        [peer_dns, ($settings.peer_dns != null), null, { peer-dns $settings.peer_dns }]
        [ci_jobs, $settings.ci_jobs, "CI job", { ci-jobs }]
        [nix_builds, $settings.nix_builds, "Nix build", { nix-builds }]
        [backup, $settings.backup, "backup", { backup }]
        [scrub, $settings.scrub, "scrub or resilver", { scrub }]
        [open_files, ($settings.open_files_under | is-not-empty), null, { open-files $settings.open_files_under }]
        [wolf, $settings.wolf, null, { wolf }]
    ]
    | where enabled
}

# A check that fails counts as busy, so that a broken one never allows a reboot.
def busy-reasons [settings: record]: nothing -> list<string> {
    checks $settings
    | each {|row|
        try { do $row.check } catch {|err|
            print -e $"scheduled-reboot: ($row.name): ($err.msg)"
            $"could not check ($row.name)"
        }
    }
    | compact
}

# The reason to reboot now. When there is none, prints why and returns null.
# What is in the way of a reboot that isn't due is only looked for on request.
def clear-to-reboot [settings: record, --report-busy]: nothing -> any {
    let due = due-reason $settings.max_uptime_days
    if $due == null {
        if not $report_busy {
            print "no reboot due"
            return null
        }
        let busy = busy-reasons $settings
        if ($busy | is-empty) {
            print "no reboot due, nothing in the way"
        } else {
            print $"no reboot due; in the way: ($busy | str join '; ')"
        }
        return null
    }
    let busy = busy-reasons $settings
    if ($busy | is-not-empty) {
        print $"reboot due \(($due)), skipped: ($busy | str join '; ')"
        return null
    }
    $due
}

def require-root [] {
    if ($env.SCHEDULED_REBOOT_ROOT? | default "" | is-empty) and not (is-admin) {
        fail "run as root; other users can't see every open file"
    }
}

# When a reboot first became due, or null if the file holds no readable time.
def recorded-time [path: string]: nothing -> any {
    if ($path | path exists) {
        # Decoded first, since `into int` reads non-UTF-8 bytes as a number.
        try { open --raw $path | into binary | decode utf-8 | into int }
    }
}

# Renames into place, so that a reader never sees half a file.
def write-atomically [path: string]: string -> nothing {
    let partial = $"($path).tmp"
    $in | save --force $partial
    mv --force $partial $path
}

# Reboot a server when it is due and idle.
def main [] {
    fail "expected run, check, status or tasks"
}

# Reboot if a reboot is due and nothing is in the way.
def "main run" [] {
    require-root
    let settings = load-settings
    if $settings.manual { fail "this host is rebooted by hand" }

    let due = clear-to-reboot $settings
    if $due != null {
        print $"reboot due \(($due)), rebooting"
        ^systemctl reboot
    }
}

# Print what `run` would decide, and what is in the way, without rebooting.
def "main check" [] {
    require-root
    let due = clear-to-reboot --report-busy (load-settings)
    if $due != null {
        print $"reboot due \(($due)), nothing in the way"
    }
}

# Write whether a reboot is due, and since when, for node_exporter.
def "main status" [] {
    let settings = load-settings
    let due = due-reason $settings.max_uptime_days
    let state = rooted /var/lib/scheduled-reboot
    let metrics = $state | path join metrics
    let due_since = $state | path join due-since
    let labels = if $settings.manual { '{mode="manual"}' } else { '{mode="automatic"}' }
    mkdir $metrics

    # Only a host on a schedule can be overdue, and one that has just been given a
    # schedule starts counting then.
    let samples = if $due == null or $settings.manual {
        rm --force $due_since
        [$"scheduled_reboot_due($labels) ($due != null | into int)"]
    } else {
        if (recorded-time $due_since) == null {
            date now | format date "%s" | write-atomically $due_since
        }
        let since = recorded-time $due_since
        [
            $"scheduled_reboot_due($labels) 1"
            $"scheduled_reboot_due_since_timestamp_seconds($labels) ($since)"
        ]
    }
    $samples | each { $"($in)\n" } | str join | write-atomically ($metrics | path join scheduled_reboot.prom)
}

# Write which of the host's own tasks are running, for node_exporter: 1 for
# running, 0 for not, and -1 for one that could not be checked.
def "main tasks" [] {
    let metrics = rooted /var/lib/scheduled-reboot/metrics
    mkdir $metrics
    checks (load-settings)
    | where task != null
    | each {|row|
        let running = try { (do $row.check) != null | into int } catch {|err|
            print -e $"scheduled-reboot: ($row.name): ($err.msg)"
            -1
        }
        $"server_task_running{task=\"($row.task)\"} ($running)\n"
    }
    | str join
    | write-atomically ($metrics | path join server_tasks.prom)
}
