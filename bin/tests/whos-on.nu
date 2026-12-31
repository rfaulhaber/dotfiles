#!/usr/bin/env nu
# Exercises whos-on.nu against a stubbed curl, so nothing here asks a real
# service.
#
#   nu bin/tests/whos-on.nu
use std/assert

let script = ($env.CURRENT_FILE | path dirname | path dirname | path join whos-on.nu)
let tmp = (mktemp -d)
let base_path = $env.PATH

$env.SCRIPT = $script

const idle = {
  jellyfin: '[{"UserName":"ryan","Client":"Jellyfin Web","DeviceName":"Firefox"}]'
  plex: '<?xml version="1.0" encoding="UTF-8"?><MediaContainer size="0"></MediaContainer>'
  navidrome: '{"subsonic-response":{"status":"ok","version":"1.16.1","nowPlaying":{}}}'
  sessions: '{"success":true,"sessions":[]}'
  lobbies: '{"success":true,"lobbies":[]}'
  profiles: '{"success":true,"profiles":[{"id":"p1","name":"ryan","icon_png_path":"","pin":[1,2,3,4],"apps":[]},{"id":"p2","name":"juni","icon_png_path":"","apps":[]}]}'
}

# Every service answering, with nobody on any of them.
def --env new-case [] {
  let dir = ($tmp | path join (random uuid))
  $env.CASE = $dir
  $env.PATH = ($base_path | prepend ($dir | path join stubs))
  $env.WHOS_ON_CONFIG = ($dir | path join config.json)
  mkdir ($dir | path join stubs) ($dir | path join answers)
  "jellyfin-key\n" | save ($dir | path join jellyfin-key)
  "plex-token\n" | save ($dir | path join plex-token)
  "nds_key\n" | save ($dir | path join navidrome-key)
  {
    state_dir: ($dir | path join state)
    services: {
      jellyfin: {server: vulcan, url: "http://jellyfin.test", token_file: ($dir | path join jellyfin-key)}
      plex: {server: vulcan, url: "http://plex.test", token_file: ($dir | path join plex-token)}
      navidrome: {server: atlas, url: "http://navidrome.test", token_file: ($dir | path join navidrome-key)}
      wolf: {server: vulcan, url: "http://localhost", socket: "/tmp/sockets/wolf.sock"}
    }
  } | to json | save $env.WHOS_ON_CONFIG
  for answer in ($idle | transpose name body) { answers $answer.name $answer.body }
  # The request arrives on stdin, so its arguments must hold no credential.
  let stub = ($dir | path join stubs curl)
  $"#!/bin/sh
echo \"$*\" >> '($dir)/curl-args'
request=$\(cat)
echo \"$request\" >> '($dir)/curl-requests'
case \"$request\" in
  *jellyfin.test/Sessions*) name=jellyfin ;;
  *plex.test/status/sessions*) name=plex ;;
  *navidrome.test/rest/getNowPlaying*) name=navidrome ;;
  */api/v1/sessions*) name=sessions ;;
  */api/v1/lobbies*) name=lobbies ;;
  */api/v1/profiles*) name=profiles ;;
  *) exit 6 ;;
esac
[ -e '($dir)/answers/'$name ] || { echo 'curl: \(7) Failed to connect' >&2; exit 7; }
cat '($dir)/answers/'$name
" | save $stub
  ^chmod +x $stub
}

def answers [name: string, body: string] {
  $body | save --force ($env.CASE | path join answers $name)
}

def silent [name: string] { rm ($env.CASE | path join answers $name) }

def publish [] {
  let result = (^nu $env.SCRIPT publish | complete)
  assert equal $result.exit_code 0 $result.stderr
}

def published []: nothing -> record {
  open --raw ($env.CASE | path join state public now.json) | from json
}

def rows []: nothing -> table {
  publish
  (published).rows
}

def row [service: string]: nothing -> record {
  let found = (rows | where service == $service)
  assert equal ($found | length) 1 ($found | to json)
  $found | first | select who what state
}

def metrics []: nothing -> string {
  open --raw ($env.CASE | path join state metrics whos_on.prom)
}

def assert-metric [line: string] {
  assert ($line in (metrics | lines)) $"($line) is missing from:\n(metrics)"
}

def assert-no-metric [prefix: string] {
  assert (metrics | lines | all {|line| not ($line starts-with $prefix) }) (metrics)
}

print "nobody anywhere"
do {
  new-case
  let rows = (rows)
  assert equal $rows.service [Jellyfin Plex Navidrome Wolf]
  assert ($rows | all {|row| $row.who == "nobody" and $row.state == "" and $row.since == null })
  assert-metric 'whos_on_server_state{server="vulcan"} 0'
  assert-metric 'whos_on_server_state{server="atlas"} 0'
  assert-metric 'whos_on_people 0'
  assert-metric 'whos_on_streams{service="Jellyfin",server="vulcan",state="playing"} 0'
}

print "credentials reach the services, but no argument list"
do {
  new-case
  publish
  let requests = (open --raw ($env.CASE | path join curl-requests))
  assert ($requests | str contains 'MediaBrowser Token=\"jellyfin-key\""') $requests
  assert ($requests | str contains 'X-Plex-Token: plex-token"') $requests
  assert ($requests | str contains 'apiKey=nds_key&') $requests
  assert ($requests | str contains '/tmp/sockets/wolf.sock"') $requests
  let args = (open --raw ($env.CASE | path join curl-args))
  assert ($args !~ 'key|token') $args
}

print "Jellyfin: an episode and a paused film"
do {
  new-case
  answers jellyfin ([
    {UserName: juni, NowPlayingItem: {Name: "Pilot", SeriesName: 'The "Show"', ParentIndexNumber: 2, IndexNumber: 4, Type: Episode}, PlayState: {IsPaused: false}}
    {UserName: ryan, NowPlayingItem: {Name: "A Film", Type: Movie}, PlayState: {IsPaused: true}}
    {UserName: idle}
  ] | to json)
  let found = (rows | where service == Jellyfin | select who what state)
  assert equal $found [
    [who, what, state];
    [juni, 'The "Show" S02E04', playing]
    [ryan, "A Film", paused]
  ]
  assert-metric 'whos_on_server_state{server="vulcan"} 2'
  assert-metric 'whos_on_people 1'
  assert-metric 'whos_on_streams{service="Jellyfin",server="vulcan",state="playing"} 1'
  assert-metric 'whos_on_streams{service="Jellyfin",server="vulcan",state="paused"} 1'
}

print "Jellyfin: an episode without numbers"
do {
  new-case
  answers jellyfin '[{"UserName":"juni","NowPlayingItem":{"Name":"Special","SeriesName":"Show","Type":"Episode"},"PlayState":{"IsPaused":false}}]'
  assert equal (row Jellyfin) {who: juni, what: "Show: Special", state: playing}
}

print "Plex"
do {
  new-case
  answers plex '<?xml version="1.0" encoding="UTF-8"?>
<MediaContainer size="3">
<Video type="episode" title="Pilot" grandparentTitle="Tom &amp; Co" parentIndex="1" index="12"><Media id="1"/><User id="1" title="juni"/><Player state="buffering" title="TV"/></Video>
<Video type="movie" title="A Film"><User id="2" title="ryan"/><Player state="paused" title="Phone"/></Video>
<Track type="track" title="Theme" guid="library://x"><User id="2" title="ryan"/><Player state="playing"/></Track>
</MediaContainer>'
  let found = (rows | where service == Plex | select who what state)
  assert equal $found [
    [who, what, state];
    [juni, "Tom & Co S01E12", playing]
    [ryan, "A Film", paused]
  ]
}

print "Navidrome"
do {
  new-case
  answers navidrome '{"subsonic-response":{"status":"ok","nowPlaying":{"entry":[{"username":"ryan","title":"Song","artist":"Band","state":"starting"},{"username":"juni","title":"Other","artist":"Band","state":"paused"}]}}}'
  let found = (rows | where service == Navidrome | select who what state)
  assert equal $found [
    [who, what, state];
    [ryan, "Band: Song", playing]
    [juni, "Band: Other", paused]
  ]
  assert-metric 'whos_on_server_state{server="atlas"} 2'
  assert-metric 'whos_on_server_state{server="vulcan"} 0'
}

print "Wolf: playing"
do {
  new-case
  answers sessions '{"success":true,"sessions":[{"client_ip":"192.0.2.7","client_id":"11","aes_key":"SECRET","app_id":"1"}]}'
  answers lobbies '{"success":true,"lobbies":[{"id":"l1","name":"Steam","started_by_profile_id":"p2","connected_sessions":["11"]}]}'
  assert equal (row Wolf) {who: juni, what: Steam, state: playing}
  let output = (open --raw ($env.CASE | path join state public now.json)) + (metrics)
  assert not ($output | str contains SECRET)
}

print "Wolf: playing together"
do {
  new-case
  answers sessions '{"success":true,"sessions":[{"client_ip":"192.0.2.7","client_id":"11"},{"client_ip":"192.0.2.8","client_id":"12"}]}'
  answers lobbies '{"success":true,"lobbies":[{"id":"l1","name":"Steam","started_by_profile_id":"p2","connected_sessions":["11","12"]}]}'
  assert equal (row Wolf) {who: juni, what: "Steam (2 connected)", state: playing}
  assert-metric 'whos_on_people 2'
}

print "Wolf: a game left open by a disconnected device"
do {
  new-case
  answers sessions '{"success":true,"sessions":[{"client_ip":"192.0.2.7","client_id":"11"}]}'
  answers lobbies '{"success":true,"lobbies":[{"id":"l1","name":"Steam","started_by_profile_id":"p1","connected_sessions":[]}]}'
  let found = (rows | where service == Wolf | select who what state)
  assert equal $found [
    [who, what, state];
    [ryan, Steam, "left open"]
    ["device 192.0.2.7", "no game", "in menu or disconnected"]
  ]
  assert-metric 'whos_on_server_state{server="vulcan"} 1'
  assert-metric 'whos_on_people 0'
  assert-metric 'whos_on_streams{service="Wolf",server="vulcan",state="left_open"} 1'
  assert-metric 'whos_on_streams{service="Wolf",server="vulcan",state="menu"} 1'
}

print "Wolf: a lobby started by a profile that no longer exists"
do {
  new-case
  answers lobbies '{"success":true,"lobbies":[{"id":"l1","name":"Steam","started_by_profile_id":"gone","connected_sessions":["11"]}]}'
  assert equal (row Wolf) {who: "someone", what: Steam, state: playing}
}

print "one person on two services is one person"
do {
  new-case
  answers jellyfin '[{"UserName":"Ryan","NowPlayingItem":{"Name":"A Film","Type":"Movie"},"PlayState":{"IsPaused":false}}]'
  answers navidrome '{"subsonic-response":{"status":"ok","nowPlaying":{"entry":[{"username":"ryan","title":"Song","artist":"Band","state":"playing"}]}}}'
  publish
  assert-metric 'whos_on_people 1'
}

print "a service that gives no usable answer is unknown"
for case in [
  [name, service, body];
  [jellyfin, Jellyfin, null]
  [jellyfin, Jellyfin, ""]
  [jellyfin, Jellyfin, "{}"]
  [jellyfin, Jellyfin, "<html>"]
  [plex, Plex, null]
  [plex, Plex, ""]
  [plex, Plex, "<html></html>"]
  [plex, Plex, "<MediaContainer></MediaContainer>"]
  [navidrome, Navidrome, null]
  [navidrome, Navidrome, '{"subsonic-response":{"status":"failed","error":{"code":40}}}']
  [navidrome, Navidrome, '{"subsonic-response":{"status":"ok"}}']
  [sessions, Wolf, null]
  [lobbies, Wolf, '{"success":false,"error":"no"}']
  [lobbies, Wolf, '{"success":true}']
  [profiles, Wolf, null]
] {
  new-case
  if $case.body == null { silent $case.name } else { answers $case.name $case.body }
  let context = $"($case.name): ($case.body)"
  assert equal (row $case.service) {who: unknown, what: "", state: "could not check"} $context
  let server = (if $case.service == Navidrome { "atlas" } else { "vulcan" })
  assert-metric $'whos_on_service_up{service="($case.service)",server="($server)"} 0'
  assert-metric $'whos_on_server_state{server="($server)"} 3'
  assert-no-metric $'whos_on_streams{service="($case.service)"'
}

print "a missing credential is unknown, and the others still work"
do {
  new-case
  rm ($env.CASE | path join plex-token)
  let rows = (rows)
  assert equal ($rows | where who == unknown | get service) [Plex]
  assert equal ($rows | where who == nobody | get service) [Jellyfin Navidrome Wolf]
}

print "someone playing outranks a service that is down"
do {
  new-case
  silent plex
  answers jellyfin '[{"UserName":"juni","NowPlayingItem":{"Name":"A Film","Type":"Movie"},"PlayState":{"IsPaused":false}}]'
  publish
  assert-metric 'whos_on_server_state{server="vulcan"} 2'
}

print "a service that is down outranks a paused stream"
do {
  new-case
  silent plex
  answers jellyfin '[{"UserName":"juni","NowPlayingItem":{"Name":"A Film","Type":"Movie"},"PlayState":{"IsPaused":true}}]'
  publish
  assert-metric 'whos_on_server_state{server="vulcan"} 3'
}

print "since is kept while nothing changes"
do {
  new-case
  let film = {|paused| [{UserName: juni, NowPlayingItem: {Name: "A Film", Type: Movie}, PlayState: {IsPaused: $paused}}] | to json }
  answers jellyfin (do $film false)
  let first = (rows | where service == Jellyfin | first).since
  sleep 20ms
  assert equal (rows | where service == Jellyfin | first).since $first
  sleep 20ms
  answers jellyfin (do $film true)
  assert ((rows | where service == Jellyfin | first).since > $first)
}

print "since starts over after a gap, and after an unreadable file"
do {
  new-case
  answers jellyfin '[{"UserName":"juni","NowPlayingItem":{"Name":"A Film","Type":"Movie"},"PlayState":{"IsPaused":false}}]'
  publish
  let file = ($env.CASE | path join state public now.json)
  let old = (published)
  $old
  | upsert checked_at 1000
  | upsert rows ($old.rows | each {|row| if $row.since == null { $row } else { $row | upsert since 1000 } })
  | to json | save --force $file
  assert ((rows | where service == Jellyfin | first).since > 1000)
  "not json" | save --force $file
  assert ((rows | where service == Jellyfin | first).since > 1000)
}

print "no name or title reaches the metrics"
do {
  new-case
  answers jellyfin '[{"UserName":"juni","NowPlayingItem":{"Name":"A Film","Type":"Movie"},"PlayState":{"IsPaused":false}}]'
  answers lobbies '{"success":true,"lobbies":[{"id":"l1","name":"Steam","started_by_profile_id":"p1","connected_sessions":["1"]}]}'
  publish
  assert (metrics | $in !~ 'juni|ryan|Film|Steam') (metrics)
}

print "check prints without writing"
do {
  new-case
  let result = (^nu $env.SCRIPT check | complete)
  assert equal $result.exit_code 0 $result.stderr
  assert ($result.stdout | str contains nobody) $result.stdout
  assert not ($env.CASE | path join state | path exists)
}

rm --recursive $tmp
print "ok"
