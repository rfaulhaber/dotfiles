#!/usr/bin/env nu

# Reports who is watching, listening or playing on Jellyfin, Plex, Navidrome and
# Wolf. `check` prints it and `publish` writes it for the "Who's on" dashboard:
# counts to a metrics file for node_exporter, and names and titles to a JSON file
# that Grafana reads live. Prometheus would keep a name or title for as long as
# its other data, so none may reach the metrics.
# The settings are in the JSON file named by $env.WHOS_ON_CONFIG. Only root can
# open Wolf's socket and the credentials.

# In the order they are listed on the dashboard.
const names = {jellyfin: "Jellyfin", plex: "Plex", navidrome: "Navidrome", wolf: "Wolf"}

# How each state is shown.
const states = {
    playing: "playing"
    paused: "paused"
    left_open: "left open"
    menu: "in menu or disconnected"
}

# Takes curl's options as a record. They go through stdin because every user can
# read the arguments of a running process.
def fetch [options: record]: nothing -> string {
    let config = $options | transpose key value | each {|o| $"($o.key) = ($o.value | to json)" } | str join "\n"
    let result = $config | ^curl --silent --show-error --fail --max-time 8 --config - | complete
    if $result.exit_code != 0 {
        error make {msg: ($result.stderr | str trim)}
    }
    $result.stdout
}

def token [service: record]: nothing -> string {
    open --raw $service.token_file | str trim
}

# Anything but a list says nothing about who is there.
def expect-list [what: string]: any -> list {
    let value = $in
    if ($value | describe) !~ '^(list|table)' {
        error make {msg: $"expected a list of ($what)"}
    }
    $value
}

def episode-title [show: string, season: any, episode: any, title: string]: nothing -> string {
    if $season == null or $episode == null { return $"($show): ($title)" }
    let pad = {|number| $number | into string | fill --alignment right --character "0" --width 2 }
    $"($show) S(do $pad $season)E(do $pad $episode)"
}

def jellyfin [service: record]: nothing -> list<any> {
    fetch {
        url: $"($service.url)/Sessions"
        header: $"Authorization: MediaBrowser Token=\"(token $service)\""
    }
    | from json
    | expect-list sessions
    | where {|session| $session.NowPlayingItem? != null }
    | each {|session|
        let item = $session.NowPlayingItem
        {
            who: ($session.UserName? | default "someone")
            what: (
                if $item.SeriesName? == null { $item.Name } else {
                    episode-title $item.SeriesName $item.ParentIndexNumber? $item.IndexNumber? $item.Name
                }
            )
            state: (if ($session.PlayState?.IsPaused? | default false) { "paused" } else { "playing" })
        }
    }
}

# Asked directly rather than through Tautulli, which reports success with no
# sessions when it can't reach Plex.
def plex [service: record]: nothing -> list<any> {
    let container = fetch {
        url: $"($service.url)/status/sessions"
        header: $"X-Plex-Token: (token $service)"
    } | from xml
    if $container.tag? != "MediaContainer" or $container.attributes.size? == null {
        error make {msg: "Plex sent something other than its sessions"}
    }
    $container.content
    # Theme music that plays while browsing.
    | where {|entry| $entry.tag != null and not ($entry.attributes.guid? | default "" | str starts-with "library://") }
    | each {|entry|
        let item = $entry.attributes
        let nested = {|tag| $entry.content | where tag == $tag | get --optional 0.attributes | default {} }
        let show = if $item.type? == "episode" { $item.grandparentTitle? }
        {
            who: ((do $nested User).title? | default "someone")
            what: (
                if $show == null { $item.title } else {
                    episode-title $show $item.parentIndex? $item.index? $item.title
                }
            )
            state: (if (do $nested Player).state? == "paused" { "paused" } else { "playing" })
        }
    }
}

def navidrome [service: record]: nothing -> list<any> {
    let query = {apiKey: (token $service), v: "1.16.1", c: "whos-on", f: "json"} | url build-query
    let response = fetch {url: $"($service.url)/rest/getNowPlaying?($query)"} | from json | get subsonic-response
    if $response.status != "ok" {
        error make {msg: $"Navidrome refused the request: ($response.error?.message? | default 'no reason given')"}
    }
    # With nobody listening this is present but has no `entry`.
    if $response.nowPlaying? == null {
        error make {msg: "Navidrome left out what is playing"}
    }
    $response.nowPlaying.entry?
    | default []
    | expect-list entries
    | each {|entry|
        {
            who: $entry.username
            what: (if ($entry.artist? | is-empty) { $entry.title } else { $"($entry.artist): ($entry.title)" })
            state: (if $entry.state? == "paused" { "paused" } else { "playing" })
        }
    }
}

# The answers also hold stream keys and profile PINs, so nothing is passed on
# whole.
def wolf [service: record]: nothing -> list<any> {
    let answers = [sessions lobbies profiles] | each {|kind|
        let response = fetch {url: $"($service.url)/api/v1/($kind)", unix-socket: $service.socket} | from json
        if $response.success? != true {
            error make {msg: $"Wolf refused to list its ($kind)"}
        }
        {$kind: ($response | get --optional $kind | expect-list $kind)}
    } | into record

    # A lobby is a running game. It outlives its players' connections until
    # someone quits it.
    let games = $answers.lobbies | each {|lobby|
        let connected = $lobby.connected_sessions | length
        {
            who: ($answers.profiles | where id == $lobby.started_by_profile_id | get --optional 0.name | default "someone")
            what: (if $connected > 1 { $"($lobby.name) \(($connected) connected)" } else { $lobby.name })
            state: (if $connected > 0 { "playing" } else { "left_open" })
            people: $connected
        }
    }
    # Wolf keeps a session after its device disconnects, and doesn't say so.
    let in_game = $answers.lobbies | each { get connected_sessions } | flatten
    let elsewhere = $answers.sessions
    | where {|session| $session.client_id? not-in $in_game }
    | each {|session| {who: $"device ($session.client_ip)", what: "no game", state: "menu"} }
    $games ++ $elsewhere
}

# One record per configured service. `streams` is null when it couldn't be asked.
def ask-everyone []: nothing -> table {
    let services = (open --raw $env.WHOS_ON_CONFIG | from json).services
    $names
    | transpose kind name
    | where kind in ($services | columns)
    | par-each --keep-order {|entry|
        let service = $services | get $entry.kind
        let streams = try {
            match $entry.kind {
                "jellyfin" => { jellyfin $service }
                "plex" => { plex $service }
                "navidrome" => { navidrome $service }
                "wolf" => { wolf $service }
            }
        } catch {|err|
            print -e $"whos-on: ($entry.name): ($err.msg)"
            null
        }
        {name: $entry.name, server: $service.server, streams: $streams}
    }
}

# What the dashboard lists: every stream, and a line for each service without one.
def rows [services: table]: nothing -> table {
    $services | each {|service|
        let base = {service: $service.name, server: $service.server}
        if $service.streams == null {
            [($base | merge {who: "unknown", what: "", state: "could not check"})]
        } else if ($service.streams | is-empty) {
            [($base | merge {who: "nobody", what: "", state: ""})]
        } else {
            $service.streams | each {|stream|
                $base | merge {who: $stream.who, what: $stream.what, state: ($states | get $stream.state)}
            }
        }
    } | flatten
}

def playing-people [services: table]: nothing -> int {
    let playing = $services.streams | compact | flatten | where state == "playing"
    # A name counts once however many things it is playing. A shared game names
    # only who started it.
    let named = $playing | each {|stream| $stream.who | str lowercase } | uniq | length
    let others = $playing | each {|stream| ($stream.people? | default 1) - 1 } | append 0 | math sum
    $named + $others
}

# 0 idle, 1 only paused or left open, 2 in use, 3 unknown.
def server-state [services: table]: nothing -> int {
    let states = $services.streams | compact | flatten | get --optional state | compact
    if "playing" in $states {
        2
    } else if ($services.streams | any { $in == null }) {
        3
    } else if ($states | is-not-empty) {
        1
    } else {
        0
    }
}

def metrics [services: table, now: datetime]: nothing -> string {
    let per_service = $services | each {|service|
        let labels = $'service="($service.name)",server="($service.server)"'
        let up = $"whos_on_service_up{($labels)} ($service.streams != null | into int)"
        if $service.streams == null { return [$up] }
        [$up] ++ ($states | columns | each {|state|
            let count = $service.streams | where {|stream| $stream.state == $state } | length
            $'whos_on_streams{($labels),state="($state)"} ($count)'
        })
    } | flatten
    let per_server = $services.server | uniq | each {|server|
        $'whos_on_server_state{server="($server)"} (server-state ($services | where server == $server))'
    }
    [
        ...$per_service
        ...$per_server
        $"whos_on_people (playing-people $services)"
        # node_exporter goes on publishing a file nothing updates, so the
        # dashboard needs this to tell a current answer from an old one.
        $"whos_on_checked_timestamp_seconds ($now | format date '%s')"
    ] | each { $"($in)\n" } | str join
}

# No service reports when a stream began, so `since` is when it was first seen in
# its present state.
def add-since [previous: record, now: int]: table -> table {
    each {|row|
        let since = if $row.state in ($states | values) {
            $previous.rows
            | where service == $row.service and who == $row.who and what == $row.what and state == $row.state
            | get --optional 0.since
            | default $now
        }
        $row | merge {since: $since, checked: $now}
    }
}

# The last answer, unless it is too old to say what happened in between.
def previous [path: string, now: int]: nothing -> record {
    let nothing = {rows: []}
    if not ($path | path exists) { return $nothing }
    try {
        let last = open --raw $path | from json
        if $now - $last.checked_at < 300_000 { $last } else { $nothing }
    } catch { $nothing }
}

# Renames into place, so that a reader never sees half a file.
def write-atomically [path: string]: string -> nothing {
    let partial = $"($path).tmp"
    $in | save --force $partial
    mv --force $partial $path
}

# Show who is using the servers.
def main [] {
    print -e "whos-on: expected check or publish"
    exit 1
}

# Print who is on.
def "main check" []: nothing -> table {
    rows (ask-everyone)
}

# Write who is on for the dashboard.
def "main publish" [] {
    let state_dir = (open --raw $env.WHOS_ON_CONFIG | from json).state_dir
    let public = $state_dir | path join public
    let metrics_dir = $state_dir | path join metrics
    mkdir $public $metrics_dir

    let services = ask-everyone
    let now = date now
    let now_ms = ($now | into int) // 1_000_000
    let file = $public | path join now.json
    let rows = rows $services | add-since (previous $file $now_ms) $now_ms

    {checked_at: $now_ms, rows: $rows} | to json | write-atomically $file
    metrics $services $now | write-atomically ($metrics_dir | path join whos_on.prom)
}
