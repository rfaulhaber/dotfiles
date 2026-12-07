#!/usr/bin/env nu

# Import a batch of Bandcamp purchases into the atlas music library.
#
# Bandcamp hands you one .zip per album. This unzips each, reads the embedded
# tags to derive Artist / Album / Year, previews the plan, and on confirmation
# rsyncs every album into /data/music/<Artist>/<Album>/ on atlas — the shared
# directory Navidrome streams from and Lidarr manages.
#
# Hybrid registration: after the files land, it asks Lidarr (over its API) to
# look the artist up in MusicBrainz. On a match the artist is added as an
# UNMONITORED catalog entry (we already own the music — monitoring would send
# Lidarr off downloading "missing" albums) and RefreshArtist links the files in
# place. On no match — common for Bandcamp-exclusive / self-released artists —
# the files are still on disk and Navidrome serves them; only the Lidarr catalog
# entry is skipped. Either way the music plays.
#
# Lidarr lives behind gluetun on atlas:8686. Its published podman port is
# reachable on the LAN (DNAT happens before the nixos firewall), so the API
# calls go straight to http://atlas:8686 — this keeps artist names with quotes
# (Guns N' Roses) out of any remote shell command line. The API key is read once
# from atlas's config.xml over ssh. A preflight disables the Lidarr branch
# cleanly if the API can't be reached.
#
# Usage:
#   nu bin/bandcamp-import.nu ~/Downloads/bandcamp           # transfer + register
#   nu bin/bandcamp-import.nu ~/Downloads/bandcamp --dry-run # preview only
#   nu bin/bandcamp-import.nu ~/dl --no-lidarr               # Navidrome only
#   nu bin/bandcamp-import.nu ~/dl -y                        # skip confirmation
#
# Batch mode (`batch` subcommand) is the non-interactive flavor of the same
# pipeline, meant to run ON atlas under the bandcamp-import systemd path unit
# (modules.services.bandcamp-import). It drains a drop directory instead of
# taking a one-off folder: album zips and loose single tracks arrive in
# <watch>/incoming, albums are placed locally (no ssh), the Lidarr key is read
# from a local path, and every dropped file ends up in <watch>/archive or
# <watch>/failed. See "main batch" at the bottom for the path-unit contract.
#   nu bin/bandcamp-import.nu batch /data/import/bandcamp
#
# `resolve` is a read-only check, run on atlas: it shows which MusicBrainz
# artists a credit and album would be filed under and whether Lidarr already
# has them.
#   nu bin/bandcamp-import.nu resolve "Howie Lee" "Sun, Dew, Gold Arise (Part 1)"
#
# Requires locally: unzip, rsync, ffprobe (ffmpeg). If missing:
#   nix shell nixpkgs#unzip nixpkgs#rsync nixpkgs#ffmpeg
#
# Debug logging (opt-in, written to stderr so it never pollutes the result
# table on stdout): set BANDCAMP_DEBUG to 1/true/yes/on, e.g.
#   BANDCAMP_DEBUG=1 nu bin/bandcamp-import.nu ~/dl --dry-run
# The API key is never logged — only its source path and length.

const AUDIO_EXTS = [flac mp3 m4a ogg opus wav aiff aif alac wv]

# Bandcamp sells individual tracks as bare audio files rather than a zip. One
# with no album tag is filed here rather than under its own title, so a run of
# single purchases collects in one directory instead of scattering one-track
# albums across the artist.
const SINGLES_ALBUM = "Singles"


def debug-on []: nothing -> bool {
  ($env.BANDCAMP_DEBUG? | default "" | str lowercase) in ["1" "true" "yes" "on"]
}

# Diagnostic line on stderr, gated by BANDCAMP_DEBUG. stdout stays reserved for
# the result table so the script composes in a pipeline.
def dbg [msg: string] {
  if (debug-on) { print -e $"(ansi dark_gray)[debug] ($msg)(ansi reset)" }
}

# Bandcamp filenames sanitize cleanly, but tags can carry a stray slash that
# would otherwise fork the path. Only '/' is illegal in a path component on
# Linux; leave everything else intact so titles round-trip faithfully.
def sanitize [s: string]: nothing -> string {
  $s | str replace -a "/" "-" | str trim
}

# Case-insensitive tag lookup: ffprobe normalizes FLAC vorbis comments to lower
# case but ID3/MP4 atoms can surface as Artist/ARTIST. Returns the first present
# name's value, else null.
def tag-get [tags: record, names: list<string>]: nothing -> any {
  for n in $names {
    let hit = ($tags | columns | where {|c| ($c | str lowercase) == ($n | str lowercase) })
    if ($hit | is-not-empty) {
      return ($tags | get ($hit | first))
    }
  }
  null
}

# Tags sharpen artist/year (e.g. album_artist on compilations) but aren't
# required — Bandcamp's "Artist - Album" naming carries the fallback. Returns {}
# when ffprobe is absent so the caller degrades to filename parsing.
def ffprobe-tags [file: string]: nothing -> record {
  if (which ffprobe | is-empty) {
    dbg "ffprobe absent — using filename parsing"
    return {}
  }
  let res = (try { ^ffprobe -v quiet -print_format json -show_format $file | complete } catch { null })
  if $res == null or $res.exit_code != 0 {
    dbg $"ffprobe failed on ($file | path basename) \(exit ($res.exit_code? | default 'n/a')\)"
    return {}
  }
  let tags = (try { $res.stdout | from json | get format.tags? | default {} } catch { {} })
  dbg $"ffprobe tags for ($file | path basename): [($tags | columns | str join ', ')]"
  $tags
}

# List a literal directory's immediate children. Album titles contain glob
# metacharacters — "( )", "[Deluxe]" — so we glob a relative pattern from inside
# the dir (scoped cd) rather than feeding the metacharacter-bearing path to glob.
def kids [dir: string]: nothing -> list<string> {
  do { cd $dir; glob "*" }
}

# Strip Bandcamp's single wrapper folder (a zip sometimes extracts to
# "<stem>/Artist - Album/..."). Descend through any directory that holds exactly
# one subdir and no files of its own, so the rsync source is the track folder.
def content-root [dir: string]: nothing -> string {
  let children = (kids $dir)
  let files = ($children | where {|p| ($p | path type) == "file" })
  let subdirs = ($children | where {|p| ($p | path type) == "dir" })
  if ($files | is-empty) and (($subdirs | length) == 1) {
    dbg $"descending wrapper folder ($subdirs | first | path basename)"
    content-root ($subdirs | first)
  } else {
    $dir
  }
}

def du-bytes [dir: string]: nothing -> int {
  let r = (^du -sb $dir | complete)
  if $r.exit_code != 0 { return 0 }
  try { $r.stdout | split row "\t" | first | into int } catch { 0 }
}

def four-digit-year [s: string]: nothing -> string {
  let m = ($s | parse -r '(?<y>\d{4})')
  if ($m | is-empty) { "" } else { $m | first | get y }
}

# Read one extracted album dir into a plan row. Prefers tags; falls back to
# Bandcamp's "Artist - Album" folder naming when tags are thin.
def describe-album [dir: string]: nothing -> any {
  let root = (content-root $dir)
  let audio = (
    do { cd $root; glob "**/*" --no-dir }
    | where {|p| ($p | path parse | get extension | str lowercase) in $AUDIO_EXTS }
  )
  if ($audio | is-empty) { return null }

  let tags = (ffprobe-tags ($audio | first))
  let stem = ($dir | path basename)
  let parts = ($stem | split row " - ")

  let artist = (
    tag-get $tags [album_artist albumartist artist album-artist]
    | default (if (($parts | length) > 1) { $parts | first } else { $stem })
  )
  let album = (
    tag-get $tags [album]
    | default (if (($parts | length) > 1) { $parts | skip 1 | str join " - " } else { "Unknown Album" })
  )
  let year = (four-digit-year (tag-get $tags [date year originalyear] | default ""))
  let bytes = (du-bytes $root)
  let source = (if ($tags | is-empty) { "filename" } else { "tags" })
  dbg $"parsed ($dir | path basename): artist='($artist)' album='($album)' year='($year)' tracks=($audio | length) via ($source)"

  {
    artist: (sanitize ($artist | into string))
    album: (sanitize ($album | into string))
    year: $year
    tracks: ($audio | length)
    size: $bytes
    src: $root
  }
}

# Read one loose audio file (a Bandcamp single) into a plan row. Tags lead
# here, unlike describe-album: single filenames carry no dependable
# "Artist - Title" separator ("tsubiclub-burbankhouse.flac"), so the stem is
# only a last resort. An empty tag counts as absent — ffprobe reports a blank
# rather than omitting the field on some encoders.
def describe-single [file: string]: nothing -> record {
  let tags = (ffprobe-tags $file)
  let stem = ($file | path parse | get stem)
  let parts = ($stem | split row " - ")

  let artist_tag = (tag-get $tags [album_artist albumartist artist album-artist])
  let artist = (if ($artist_tag | is-empty) {
    if (($parts | length) > 1) { $parts | first } else { $stem }
  } else {
    $artist_tag
  })

  let album_tag = (tag-get $tags [album])
  let album = (if ($album_tag | is-empty) { $SINGLES_ALBUM } else { $album_tag })

  dbg $"parsed single ($file | path basename): artist='($artist)' album='($album)'"
  {
    path: $file
    artist: (sanitize ($artist | into string))
    album: (sanitize ($album | into string))
  }
}

# --- Lidarr API (called from this host against http://atlas:8686) -------------

def parse-api-key [xml: string]: nothing -> any {
  let m = ($xml | parse -r '<ApiKey>(?<k>[^<]+)</ApiKey>')
  if ($m | is-empty) { null } else { $m | first | get k }
}

# --- Artist resolution (pure; lookups are injected as closures) ---------------

# Comparison key for names: case, punctuation and spacing differences vanish,
# but accents are kept so "Beyonce" and "Beyoncé" stay distinct.
def normalize-name [s: string]: nothing -> string {
  $s | str lowercase | str replace -a -r '[^\p{L}\p{N}]+' ' ' | str trim
}

# Credit separators. Symbols split anywhere; words split only with whitespace on
# both sides, so "Xiu Xiu", "Andrew", "Malcolm X" and "X-Ray Spex" stay whole.
const CREDIT_SEPARATOR = '(?i)(\s*[&,]\s*|\s+(?:x|feat\.?|ft\.?|and|with)\s+)'

# Every contiguous run of credit parts as {start, end, text}, longest first and
# then left to right, excluding the whole credit. The text keeps the original
# separators so it reads as the credit did. A credit that splits into any empty
# part ("A &", "A && B") is malformed, and its fragments would register the
# wrong artist, so it yields no runs.
def credit-runs [credit: string]: nothing -> list<record> {
  # Marking each separator lets one split yield alternating part/separator
  # segments without losing the separators' original text.
  let segs = ($credit | str replace -a -r $CREDIT_SEPARATOR "\u{1}${1}\u{1}" | split row "\u{1}")
  let count = (($segs | length) // 2) + 1
  let parts = (0..<$count | each {|i| $segs | get ($i * 2) })
  if ($parts | any {|p| ($p | str trim) == "" }) { return [] }

  $count..1
  | where {|len| $len < $count }
  | each {|len|
    0..($count - $len)
    | each {|start|
      let end = ($start + $len - 1)
      {start: $start, end: $end, text: ($segs | slice ($start * 2)..($end * 2) | str join)}
    }
  }
  | flatten
}

def credit-groupings [credit: string]: nothing -> list<string> {
  credit-runs $credit | get text
}

# Decide which Lidarr artists a release belongs to. Registration only ever
# follows an exact normalized match, so a wrong guess cannot create a bogus
# catalog entry. The records in `artists` are lookup results as Lidarr returned
# them, ready to POST unchanged; the first is the home artist.
def resolve-release [
  credit: string
  album: string
  album_lookup: closure
  artist_lookup: closure
]: nothing -> record<method: string, album: any, artists: list<any>> {
  let norm_credit = (normalize-name $credit)
  let norm_album = (normalize-name $album)

  # Padding with spaces makes the substring test whole-word.
  let album_hit = (
    do $album_lookup $"($credit) ($album)"
    | where {|r|
      let name = (normalize-name ($r | get -o artist.artistName | default ""))
      ((normalize-name ($r | get -o title | default "")) == $norm_album) and ($name != "") and ($" ($norm_credit) " | str contains $" ($name) ")
    }
    | get -o 0
  )
  if $album_hit != null {
    return {method: "album", album: $album_hit, artists: [$album_hit.artist]}
  }

  let whole = (exact-artist (do $artist_lookup $credit) $norm_credit)
  if $whole != null {
    return {method: "artist", album: null, artists: [$whole]}
  }

  mut taken = []
  mut found = []
  for run in (credit-runs $credit) {
    if ($taken | any {|t| $run.start <= $t.end and $t.start <= $run.end }) { continue }
    let hit = (exact-artist (do $artist_lookup $run.text) (normalize-name $run.text))
    if $hit != null {
      $taken = ($taken | append {start: $run.start, end: $run.end})
      $found = ($found | append {start: $run.start, artist: $hit})
    }
  }

  let artists = ($found | sort-by start | get artist | uniq-by foreignArtistId)
  if ($artists | is-empty) {
    {method: "none", album: null, artists: []}
  } else {
    {method: "split", album: null, artists: $artists}
  }
}

# First lookup result whose normalized name equals `norm`, or null.
def exact-artist [results: list<any>, norm: string]: nothing -> any {
  $results | where {|r| (normalize-name ($r | get -o artistName | default "")) == $norm } | get -o 0
}

def lidarr-key [host: string]: nothing -> any {
  let src = "/data/apps/lidarr/config.xml"
  let res = (^ssh -o ConnectTimeout=10 $host $"cat ($src)" | complete)
  dbg $"ssh ($host) cat ($src) -> exit ($res.exit_code)"
  if $res.exit_code != 0 {
    dbg $"ssh stderr: ($res.stderr | str trim)"
    return null
  }
  let k = (parse-api-key $res.stdout)
  if $k == null {
    dbg "no <ApiKey> element found in config.xml"
    null
  } else {
    # Never log the key itself — only enough to confirm it was read.
    dbg $"API key read from ($src): length ($k | str length)"
    $k
  }
}

# `--max-time` bounds one request; left off, the request waits indefinitely.
def lidarr-get [base: string, key: string, path: string, --max-time: duration]: nothing -> any {
  dbg $"GET ($base)/api/v1($path)"
  http get --max-time $max_time --headers ["X-Api-Key" $key] $"($base)/api/v1($path)"
}

def lidarr-post [base: string, key: string, path: string, body: any, --max-time: duration]: nothing -> any {
  dbg $"POST ($base)/api/v1($path)"
  http post --max-time $max_time --content-type application/json --headers ["X-Api-Key" $key] $"($base)/api/v1($path)" $body
}

# Resolve the root folder / profile ids the add-artist call needs, and carry
# the host<->container path pairs that to-container/to-host translate. The
# metadata profile is matched by exact name: a wrong profile would silently
# change which albums Lidarr keeps for every artist added. Null on any API
# failure or a missing profile, so callers degrade to Navidrome-only placement.
def lidarr-context [
  url: string
  key: string
  profile: string
  music_root: string
  watch_dir: string
  staging_path: string
]: nothing -> any {
  try {
    let profiles = (lidarr-get $url $key "/metadataprofile")
    let hit = ($profiles | where name == $profile | get -o 0)
    if $hit == null {
      print -e $"⚠ Lidarr metadata profile '($profile)' not found; available: ($profiles | get name | str join ', ')"
      return null
    }
    let ctx = {
      url: $url
      key: $key
      root: (lidarr-get $url $key "/rootfolder" | first | get path)
      qid: (lidarr-get $url $key "/qualityprofile" | first | get id)
      mid: $hit.id
      music_root: $music_root
      watch_dir: $watch_dir
      staging_path: $staging_path
    }
    dbg $"Lidarr context: root ($ctx.root), quality ($ctx.qid), metadata ($ctx.mid) \(($profile)\)"
    $ctx
  } catch {|e|
    dbg $"Lidarr preflight error: ($e.msg)"
    null
  }
}

# Re-root `path` from under `from` to under `to`; null when it is elsewhere or
# `from` is empty (a context built without a watch dir).
def swap-prefix [path: string, from: string, to: string]: nothing -> any {
  let base = ($from | str trim -r -c '/')
  if $base == "" { return null }
  if $path == $base {
    $to
  } else if ($path | str starts-with $"($base)/") {
    ($to | str trim -r -c '/') + ($path | str substring ($base | str length)..)
  } else {
    null
  }
}

# Lidarr runs in a container, so it sees the watch dir and music root under
# different paths than this script does.
def to-container [ctx: record, host_path: string]: nothing -> string {
  let hit = (
    [{from: $ctx.watch_dir, to: $ctx.staging_path} {from: $ctx.music_root, to: $ctx.root}]
    | each {|p| swap-prefix $host_path $p.from $p.to }
    | compact
    | get -o 0
  )
  if $hit == null { error make {msg: $"($host_path) is under neither the watch dir nor the music root"} }
  $hit
}

def to-host [ctx: record, container_path: string]: nothing -> string {
  let hit = (
    [{from: $ctx.staging_path, to: $ctx.watch_dir} {from: $ctx.root, to: $ctx.music_root}]
    | each {|p| swap-prefix $container_path $p.from $p.to }
    | compact
    | get -o 0
  )
  if $hit == null { error make {msg: $"($container_path) is under neither the staging path nor the Lidarr root"} }
  $hit
}

# The HTTP lookups resolve-release takes: each returns Lidarr's raw results.
def lidarr-lookups [ctx: record]: nothing -> record<album: closure, artist: closure> {
  {
    album: {|term| lidarr-get $ctx.url $ctx.key $"/album/lookup?(({term: $term} | url build-query))" }
    artist: {|term| lidarr-get $ctx.url $ctx.key $"/artist/lookup?(({term: $term} | url build-query))" }
  }
}

# Poll a command until it reaches a terminal state or `timeout` passes. A
# "completed" command can still have done nothing, so callers check `result`.
# A failed poll is retried until the deadline, since the command keeps running
# regardless; this never throws, and a deadline passing yields "timeout".
# `poll` replaces the HTTP lookup of a command by id.
def lidarr-wait [ctx: record, id: int, timeout: duration, --poll: closure]: nothing -> record<status: string, result: string> {
  let poll = (if $poll == null { {|id| lidarr-get $ctx.url $ctx.key $"/command/($id)" --max-time 30sec } } else { $poll })
  let deadline = ((date now) + $timeout)
  mut done: any = null
  while $done == null {
    let cmd = (try { do $poll $id } catch {|e| dbg $"command poll error: ($e.msg)"; null })
    if $cmd != null and ($cmd | get -o status) in [completed failed aborted cancelled orphaned] {
      $done = {status: $cmd.status, result: ($cmd | get -o result | default "")}
    } else if (date now) >= $deadline {
      $done = {status: "timeout", result: ""}
    } else {
      sleep 2sec
    }
  }
  $done
}

# Add the lookup candidate unmonitored unless its MusicBrainz id is already in
# the catalog (existing artists are never modified), then refresh it so its
# albums exist. A refresh that outlasts the wait is not an error; the caller
# just may not find the album yet.
def lidarr-ensure-artist [ctx: record, cand: record]: nothing -> record<artist: record, added: bool> {
  let existing = (lidarr-get $ctx.url $ctx.key "/artist" | where foreignArtistId == $cand.foreignArtistId | get -o 0)
  let artist = (if $existing != null {
    dbg $"already in Lidarr as artist id ($existing.id)"
    $existing
  } else {
    let body = ($cand | merge {
      qualityProfileId: $ctx.qid
      metadataProfileId: $ctx.mid
      rootFolderPath: $ctx.root
      monitored: false
      addOptions: { monitor: "none", searchForMissingAlbums: false }
    })
    dbg $"adding artist '($cand.artistName)'"
    lidarr-post $ctx.url $ctx.key "/artist" $body
  })

  dbg $"RefreshArtist artist id ($artist.id)"
  let cmd = (lidarr-post $ctx.url $ctx.key "/command" { name: "RefreshArtist", artistId: $artist.id })
  let done = (lidarr-wait $ctx $cmd.id 5min)
  dbg $"RefreshArtist finished: ($done.status) ($done.result)"
  {artist: $artist, added: ($existing == null)}
}

# The library album with this MusicBrainz release-group id, or null if the
# artist's refresh hasn't produced it (or the metadata profile filtered it).
def lidarr-library-album [ctx: record, artist_id: int, foreign_album_id: string]: nothing -> any {
  lidarr-get $ctx.url $ctx.key $"/album?artistId=($artist_id)"
  | where foreignAlbumId == $foreign_album_id
  | get -o 0
}

# Whether the album the release resolved to made it into the library. Lookup
# ignores the metadata profile but the library does not, so a missing library
# album means the profile filtered its type out. `profile_name` may be "" when
# the artist predates this run and its profile is unknown.
def decide-library-album [lookup_album: record, library_album: any, profile_name: string]: nothing -> record<ok: bool, reason: string> {
  if $library_album != null { return {ok: true, reason: ""} }
  let types = ([($lookup_album | get -o albumType | default "Album")] ++ ($lookup_album | get -o secondaryTypes | default []) | str join "/")
  let profile = (if $profile_name == "" { "" } else { $" '($profile_name)'" })
  {ok: false, reason: $"($types) release hidden by metadata profile($profile)"}
}

# Split manualimport items into those to import (on the target album, with
# matched tracks) and the rest. Lidarr identifies each file independently, so
# bonus files and strays come back on other albums or with no tracks.
def partition-import-items [items: list<any>, album_id: int]: nothing -> record<take: list<any>, leave: list<any>> {
  let wanted = {|i| (($i | get -o album.id) == $album_id) and (($i | get -o tracks | default [] | length) > 0) }
  {
    take: ($items | where {|i| do $wanted $i })
    leave: ($items | where {|i| not (do $wanted $i) })
  }
}

# The HTTP calls lidarr-import-release makes, as closures so its control flow
# can be exercised without a server.
def lidarr-api [ctx: record]: nothing -> record<get: closure, post: closure, wait: closure> {
  {
    get: {|path, max_time| lidarr-get $ctx.url $ctx.key $path --max-time $max_time }
    post: {|path, body, max_time| lidarr-post $ctx.url $ctx.key $path $body --max-time $max_time }
    wait: {|id, timeout| lidarr-wait $ctx $id $timeout }
  }
}

# Hand a staged album folder to Lidarr's ManualImport, forcing every file onto
# `album_id` so a mis-tagged file cannot pull the import to another album. The
# command imports exactly the ids it is given with no specification checks, so
# the identification pass is the only gate. Never throws: an HTTP error or a
# failed command comes back in `reasons` so the caller can fall back to
# placement. `imported` counts moved files by their absence from staging, which
# stays correct if the command timed out part-way or its POST errored.
#
# `settled` is false when the command may still be running: its POST errored
# (Lidarr may have accepted it anyway) or the wait timed out. Callers must not
# touch the staged files then, because Lidarr may still be moving them. It is
# true when no command was posted, or when one was observed to finish.
# `api` replaces the HTTP calls.
def lidarr-import-release [
  ctx: record
  staged: string
  artist_id: int
  album_id: int
  --api: record<get: closure, post: closure, wait: closure>
]: nothing -> record<imported: int, reasons: list<string>, settled: bool> {
  let api = (if $api == null { lidarr-api $ctx } else { $api })

  let plan = (try {
    let query = ({folder: (to-container $ctx $staged), artistId: $artist_id, filterExistingFiles: false} | url build-query)
    let found = (do $api.get $"/manualimport?($query)" 2min)
    if ($found | is-empty) { return {imported: 0, reasons: ["Lidarr found no importable files in the staged folder"], settled: true} }

    let update = (
      $found
      | each {|i|
        {id: $i.id, path: $i.path, artistId: $artist_id, albumId: $album_id, albumReleaseId: ($i | get -o albumReleaseId), quality: $i.quality, replaceExistingFiles: false}
        | compact -e albumReleaseId
      }
    )
    let parts = (partition-import-items (do $api.post "/manualimport" $update 2min) $album_id)

    # The host paths are fixed before the command is posted so the moved count
    # survives anything that goes wrong afterwards.
    let located = ($parts.take | each {|i| {item: $i, host: (try { to-host $ctx $i.path } catch { null })} })
    let stray = ($located | where host == null | get item)
    let take = ($located | where host != null)
    let leave = ($parts.leave ++ $stray)

    mut reasons = ($leave | each {|i| $i | get -o rejections | default [] | get reason } | flatten | uniq)
    if ($stray | is-not-empty) { $reasons = ($reasons | append "Lidarr reported paths outside the staging folder") }
    if ($take | is-empty) and ($reasons | is-empty) { $reasons = ["Lidarr matched no tracks to the album"] }

    {
      files: ($take | each {|t|
        let i = $t.item
        {path: $i.path, artistId: $artist_id, albumId: $album_id, albumReleaseId: ($i | get -o albumReleaseId), trackIds: ($i.tracks | get id), quality: $i.quality, indexerFlags: 0, disableReleaseSwitching: false}
        | compact -e albumReleaseId
      })
      hosts: ($take | get host)
      reasons: $reasons
    }
  } catch {|e|
    dbg $"lidarr-import-release error: ($e.msg)"
    {files: [], hosts: [], reasons: [$"Lidarr import failed: ($e.msg)"]}
  })
  if ($plan.files | is-empty) { return {imported: 0, reasons: $plan.reasons, settled: true} }

  dbg $"ManualImport ($plan.files | length) file\(s\) onto album id ($album_id)"
  let run = (try {
    let cmd = (do $api.post "/command" {name: "ManualImport", importMode: "Move", replaceExistingFiles: false, files: $plan.files} 30sec)
    let done = (do $api.wait $cmd.id 10min)
    {
      settled: ($done.status != "timeout")
      reasons: (if $done.status == "completed" and $done.result == "successful" { [] } else { [$"import command ($done.status)/($done.result)"] })
    }
  } catch {|e|
    dbg $"lidarr-import-release command error: ($e.msg)"
    {settled: false, reasons: [$"Lidarr import command failed: ($e.msg)"]}
  })

  {
    imported: ($plan.hosts | where {|h| not ($h | path exists) } | length)
    reasons: ($plan.reasons ++ $run.reasons)
    settled: $run.settled
  }
}

# Ensure the artist exists in Lidarr's catalog, then trigger a disk scan that
# links the just-placed files. Returns a status record; never throws.
def lidarr-register [base: string, key: string, root: string, qid: int, mid: int, name: string]: nothing -> record {
  try {
    let lookup = (lidarr-get $base $key $"/artist/lookup?(({term: $name} | url build-query))")
    dbg $"lookup '($name)' -> ($lookup | length) candidate\(s\)"
    if ($lookup | is-empty) { return {status: "no-match", detail: $name} }

    let cand = ($lookup | first)
    let fid = $cand.foreignArtistId
    dbg $"top candidate: '($cand.artistName)' mbid ($fid)"
    let existing = (lidarr-get $base $key "/artist" | where foreignArtistId == $fid)

    let artist = (if ($existing | is-not-empty) {
      dbg $"already in Lidarr as artist id ($existing | first | get id)"
      $existing | first
    } else {
      let body = ($cand | merge {
        qualityProfileId: $qid
        metadataProfileId: $mid
        rootFolderPath: $root
        monitored: false
        addOptions: { monitor: "none", searchForMissingAlbums: false }
      })
      dbg $"adding artist '($cand.artistName)' \(root ($root), quality ($qid), metadata ($mid)\)"
      lidarr-post $base $key "/artist" $body
    })

    dbg $"RefreshArtist artist id ($artist.id)"
    lidarr-post $base $key "/command" { name: "RefreshArtist", artistId: $artist.id } | ignore
    {
      status: (if ($existing | is-not-empty) { "exists" } else { "added" })
      detail: $artist.artistName
    }
  } catch {|e|
    dbg $"lidarr-register error: ($e.msg)"
    { status: "error", detail: ($e.msg | str substring 0..80) }
  }
}

def main [
  input_dir: path = "."        # directory of Bandcamp .zip files
  --host: string = "atlas"     # ssh target (also the Lidarr host)
  --lidarr-url: string = "http://atlas:8686"
  --lidarr-metadata-profile: string = "Studio Albums + EPs + Singles"
  --music-root: string = "/data/music"
  --dry-run                    # preview the plan, transfer nothing
  --no-lidarr                  # skip Lidarr; just place files for Navidrome
  --yes (-y)                   # skip the confirmation prompt
] {
  let zips = (glob $"($input_dir)/*.zip")
  dbg $"found ($zips | length) zip\(s\) in ($input_dir)"
  if ($zips | is-empty) {
    print -e $"(ansi yellow)No .zip files found in ($input_dir).(ansi reset)"
    exit 1
  }

  if (which ffprobe | is-empty) {
    print -e $"(ansi yellow)ffprobe not found — parsing Artist/Album from filenames. For richer tags: nix shell nixpkgs#ffmpeg(ansi reset)"
  }

  let work = (mktemp -d -t bandcamp.XXXXXX)
  dbg $"extracting to ($work)"
  let albums = (
    $zips
    | each {|zip|
        let dest = ($work | path join ($zip | path basename | str replace -r '(?i)\.zip$' ''))
        mkdir $dest
        ^unzip -q -o $zip -d $dest
        let row = (describe-album $dest)
        if $row == null {
          print -e $"(ansi yellow)⚠ no audio in ($zip | path basename) — skipping.(ansi reset)"
          null
        } else {
          $row | insert target $"($music_root)/($row.artist)/($row.album)"
        }
      }
    | where {|r| $r != null }
  )

  if ($albums | is-empty) {
    rm -rf $work
    print -e $"(ansi yellow)Nothing to import.(ansi reset)"
    exit 1
  }

  print ($albums | select artist album year tracks size target | update size {|r| $r.size | into filesize })

  if $dry_run {
    rm -rf $work
    print $"(ansi blue)Dry run — ($albums | length) album\(s\) would transfer to ($host).(ansi reset)"
    exit 0
  }

  if not $yes {
    # input needs a TTY; a non-interactive stdin means "no confirmation given".
    let resp = (try { input $"Transfer ($albums | length) album\(s\) to ($host)? [y/N] " } catch { "" })
    if ($resp | str lowercase) not-in ["y" "yes"] {
      rm -rf $work
      print "Aborted (use -y to skip confirmation)."
      exit 0
    }
  }

  # Resolve Lidarr context once. Any failure here demotes the whole run to
  # Navidrome-only rather than erroring per album.
  let lidarr = (if $no_lidarr {
    null
  } else {
    let key = (lidarr-key $host)
    if $key == null {
      print -e $"(ansi yellow)⚠ couldn't read Lidarr API key from ($host); registering nothing.(ansi reset)"
      null
    } else {
      let ctx = (lidarr-context $lidarr_url $key $lidarr_metadata_profile $music_root "" "")
      if $ctx == null {
        print -e $"(ansi yellow)⚠ Lidarr API at ($lidarr_url) unreachable; registering nothing.(ansi reset)"
      }
      $ctx
    }
  })

  let results = (
    $albums
    | each {|a|
        print $"(ansi cyan)→ ($a.artist) — ($a.album)(ansi reset)"
        dbg $"rsync ($a.src)/ -> ($host):($a.target)/"
        # -s/--protect-args keeps spaces in titles intact across the remote
        # shell; --mkpath creates the Artist/Album parents on atlas. Capture the
        # exit code (keeping live progress on the terminal, hence no pipe) so the
        # result reflects what actually transferred.
        let transferred = (try {
          ^rsync -a -s --mkpath --info=progress2 $"($a.src)/" $"($host):($a.target)/"
          $env.LAST_EXIT_CODE == 0
        } catch {
          false
        })
        if not $transferred {
          print -e $"(ansi red)✗ rsync failed for ($a.artist) — ($a.album); skipping Lidarr.(ansi reset)"
        }

        # Registering an artist whose files didn't land would tell Lidarr to scan
        # an empty folder, so gate it on a successful transfer.
        let lid = (if not $transferred {
          "skipped"
        } else if $lidarr == null {
          "skipped"
        } else {
          let r = (lidarr-register $lidarr_url $lidarr.key $lidarr.root $lidarr.qid $lidarr.mid $a.artist)
          $r.status
        })
        { artist: $a.artist, album: $a.album, transferred: $transferred, lidarr: $lid }
      }
  )

  rm -rf $work

  print ($results)
  let ok = ($results | where transferred)
  let failed = ($results | where not transferred)
  let unmatched = ($results | where lidarr == "no-match")
  if ($unmatched | is-not-empty) {
    print $"(ansi yellow)($unmatched | length) artist\(s\) not in MusicBrainz — placed for Navidrome, not catalogued in Lidarr.(ansi reset)"
  }
  print $"(ansi green)✓ ($ok | length) album\(s\) imported to ($host).(ansi reset)"
  if ($failed | is-not-empty) {
    print -e $"(ansi red)✗ ($failed | length) album\(s\) failed to transfer.(ansi reset)"
    exit 1
  }
}

# --- batch mode (systemd service on atlas) ------------------------------------
# Output here is deliberately plain — it lands in the journal, where ansi
# escapes render as literal garbage.

# Collisions (a re-dropped zip) get a timestamp prefix so an earlier archived
# or quarantined copy is never clobbered.
def unique-dest [dir: string, base: string]: nothing -> string {
  let cand = ($dir | path join $base)
  if not ($cand | path exists) {
    $cand
  } else {
    $dir | path join $"(date now | format date '%Y%m%d-%H%M%S')-($base)"
  }
}

def quarantine [zip_path: string, failed_dir: string, reason: string] {
  print -e $"✗ ($zip_path | path basename): ($reason) — quarantined in ($failed_dir)"
  mv $zip_path (unique-dest $failed_dir ($zip_path | path basename))
}

# Import a single settled zip end to end. Every path out of here moves the zip
# from incoming/ into archive/ or failed/ — leaving one behind would re-match
# the path unit's glob on exit and re-trigger the service in a tight loop.
def import-one [
  zip_path: string
  work: string
  failed_dir: string
  archive_dir: string
  music_root: string
  lidarr_url: string
  lidarr: any
]: nothing -> record {
  let name = ($zip_path | path basename)
  let skipped = { item: $name, kind: "zip", artist: null, album: null, imported: false, lidarr: "skipped" }

  # A truncated upload eventually settles (its mtime stops moving) but fails
  # the integrity test; quarantining it here is what terminates the retry loop.
  let test = (^unzip -qq -t $zip_path | complete)
  if $test.exit_code != 0 {
    quarantine $zip_path $failed_dir "corrupt or truncated zip"
    return $skipped
  }

  let dest = ($work | path join ($name | str replace -r '(?i)\.zip$' ''))
  mkdir $dest
  let ext = (^unzip -q -o $zip_path -d $dest | complete)
  if $ext.exit_code != 0 {
    rm -rf $dest
    quarantine $zip_path $failed_dir "extraction failed"
    return $skipped
  }

  let row = (describe-album $dest)
  if $row == null {
    rm -rf $dest
    quarantine $zip_path $failed_dir "no audio files inside"
    return $skipped
  }

  let target = $"($music_root)/($row.artist)/($row.album)"
  print $"→ ($row.artist) — ($row.album) \(($row.tracks) tracks\) -> ($target)"
  let xfer = (^rsync -a --mkpath $"($row.src)/" $"($target)/" | complete)
  rm -rf $dest
  if $xfer.exit_code != 0 {
    quarantine $zip_path $failed_dir $"rsync to ($target) failed: ($xfer.stderr | str trim | str substring 0..120)"
    return ($skipped | merge { artist: $row.artist, album: $row.album })
  }

  let lid = (if $lidarr == null {
    "skipped"
  } else {
    (lidarr-register $lidarr_url $lidarr.key $lidarr.root $lidarr.qid $lidarr.mid $row.artist).status
  })

  mv $zip_path (unique-dest $archive_dir $name)
  { item: $name, kind: "zip", artist: $row.artist, album: $row.album, imported: true, lidarr: $lid }
}

# Bucket one incoming/ entry by how it should be handled. The watch glob
# matches every visible entry, not just *.zip, so every entry must come out of
# here with a disposition — "other" is quarantined rather than ignored.
def classify [entry: record]: nothing -> string {
  if $entry.type != "file" { return "other" }
  let ext = ($entry.name | path parse | get extension | str lowercase)
  if $ext == "zip" {
    "zip"
  } else if $ext in $AUDIO_EXTS {
    "single"
  } else {
    "other"
  }
}

# Import loose audio files. Tracks are grouped by their derived Artist/Album
# before transfer so several singles bought off the same release land in one
# directory and Lidarr is asked about each artist once, not once per file.
# Like import-one, every path out of here moves each file out of incoming/.
def import-singles [
  files: list<string>            # absolute paths of settled loose audio files
  failed_dir: string
  archive_dir: string
  music_root: string
  lidarr_url: string
  lidarr: any
]: nothing -> list<record> {
  let groups = (
    $files
    | each {|f| describe-single $f }
    | group-by {|r| $"($r.artist)/($r.album)" }
  )

  $groups
  | transpose _key members
  | each {|g|
    let lead = ($g.members | first)
    let paths = ($g.members | get path)
    let target = $"($music_root)/($lead.artist)/($lead.album)"
    print $"→ ($lead.artist) — ($lead.album) \(($paths | length) single\(s\)\) -> ($target)"

    let xfer = (^rsync -a --mkpath ...$paths $"($target)/" | complete)
    if $xfer.exit_code != 0 {
      $g.members | each {|m|
        quarantine $m.path $failed_dir $"rsync to ($target) failed: ($xfer.stderr | str trim | str substring 0..120)"
        { item: ($m.path | path basename), kind: "single", artist: $m.artist, album: $m.album, imported: false, lidarr: "skipped" }
      }
    } else {
      let lid = (if $lidarr == null {
        "skipped"
      } else {
        (lidarr-register $lidarr_url $lidarr.key $lidarr.root $lidarr.qid $lidarr.mid $lead.artist).status
      })
      $g.members | each {|m|
        mv $m.path (unique-dest $archive_dir ($m.path | path basename))
        { item: ($m.path | path basename), kind: "single", artist: $m.artist, album: $m.album, imported: true, lidarr: $lid }
      }
    }
  }
  | flatten
}

# Non-interactive drop-directory importer, run on the media host itself by a
# systemd path unit watching <watch_dir>/incoming.
#
# Contract with PathExistsGlob: on a clean exit incoming/ must be empty —
# systemd re-checks the glob when the service deactivates and would re-fire
# immediately, forever. The glob matches every visible entry, so that covers
# album zips, loose single tracks, and anything else that lands here; a file
# with no importer is quarantined so it surfaces instead of accumulating
# unnoticed. Files still being written (mtime younger than --settle-seconds,
# e.g. an in-flight scp) are waited on *inside* this run; everything else is
# moved to archive/ (imported) or failed/ (quarantined). --max-wait-seconds
# bounds the waiting so a trickling upload can't wedge the unit; the next
# trigger simply picks it up.
def "main batch" [
  watch_dir: path                # root dir; incoming/, failed/, archive/ live beneath it
  --music-root: string = "/data/music"
  --lidarr-url: string = "http://127.0.0.1:8686"
  --lidarr-config: string = "/data/apps/lidarr/config.xml"  # local config.xml holding the API key
  --lidarr-metadata-profile: string = "Studio Albums + EPs + Singles"  # profile new artists are added with, by name
  --lidarr-staging-path: string = "/downloads/bandcamp"  # where Lidarr sees the watch dir
  --no-lidarr                    # skip Lidarr; just place files for Navidrome
  --settle-seconds: int = 60     # a zip is safe to touch once its mtime is at least this old
  --max-wait-seconds: int = 900  # stop waiting for unsettled zips after this long
] {
  let incoming = ($watch_dir | path join "incoming")
  let failed_dir = ($watch_dir | path join "failed")
  let archive_dir = ($watch_dir | path join "archive")
  # Extraction scratch on the same pool as the drop dir — multi-GB albums
  # would not fit a tmpfs /tmp. Dot-prefixed so the watch glob never sees it.
  let work = ($watch_dir | path join ".work")

  for d in [$incoming $failed_dir $archive_dir] { mkdir $d }
  if ($work | path exists) { rm -rf $work }
  mkdir $work

  let lidarr = (if $no_lidarr {
    null
  } else if not ($lidarr_config | path exists) {
    print -e $"⚠ ($lidarr_config) not found; importing without Lidarr registration."
    null
  } else {
    let key = (parse-api-key (open --raw $lidarr_config))
    if $key == null {
      print -e $"⚠ no ApiKey in ($lidarr_config); importing without Lidarr registration."
      null
    } else {
      dbg $"API key read from ($lidarr_config): length ($key | str length)"
      let ctx = (lidarr-context $lidarr_url $key $lidarr_metadata_profile $music_root $watch_dir $lidarr_staging_path)
      if $ctx == null {
        print -e $"⚠ Lidarr API at ($lidarr_url) unreachable; importing without Lidarr registration."
      }
      $ctx
    }
  })

  let started = (date now)
  mut results = []
  mut stuck = false
  loop {
    let entries = (ls $incoming)
    if ($entries | is-empty) { break }

    let now = (date now)
    let cutoff = ($now - ($settle_seconds * 1sec))
    # A future mtime (a skewed clock, or one preserved by rsync -a from
    # elsewhere) never falls behind the cutoff, so treat it as settled rather
    # than wait on it until max-wait every single trigger.
    let settled = ($entries | where {|e| $e.modified < $cutoff or $e.modified > $now })
    let ready = ($settled | insert kind {|e| classify $e })

    for z in ($ready | where kind == "zip") {
      # An unexpected error must not leave the zip in incoming/ (see the
      # contract above), so even the catch-all quarantines.
      let row = (try {
        import-one $z.name $work $failed_dir $archive_dir $music_root $lidarr_url $lidarr
      } catch {|e|
        if ($z.name | path exists) {
          quarantine $z.name $failed_dir $"unexpected error: ($e.msg | str substring 0..120)"
        }
        { item: ($z.name | path basename), kind: "zip", artist: null, album: null, imported: false, lidarr: "skipped" }
      })
      $results = ($results | append $row)
    }

    # Singles go in one call so tracks from the same release are grouped
    # before transfer rather than raced into the directory one at a time.
    let singles = ($ready | where kind == "single" | get name)
    if ($singles | is-not-empty) {
      let rows = (try {
        import-singles $singles $failed_dir $archive_dir $music_root $lidarr_url $lidarr
      } catch {|e|
        $singles | each {|f|
          if ($f | path exists) {
            quarantine $f $failed_dir $"unexpected error: ($e.msg | str substring 0..120)"
          }
          { item: ($f | path basename), kind: "single", artist: null, album: null, imported: false, lidarr: "skipped" }
        }
      })
      $results = ($results | append $rows)
    }

    for o in ($ready | where kind == "other") {
      quarantine $o.name $failed_dir "no importer for this file type"
      $results = ($results | append { item: ($o.name | path basename), kind: "other", artist: null, album: null, imported: false, lidarr: "skipped" })
    }

    # Contract guard: a handler that returned without moving its entry out
    # would spin this loop with no sleep between passes, and then the path unit
    # after it. Fail loudly and let the unit stop instead.
    let remaining = ($ready | get name | where {|f| $f | path exists })
    if ($remaining | is-not-empty) {
      print -e $"✗ ($remaining | length) item\(s\) could not be moved out of incoming/; stopping to avoid a re-trigger loop:"
      for r in $remaining { print -e $"  ($r | path basename)" }
      $stuck = true
      break
    }

    if (($entries | length) == ($settled | length)) { continue }
    if ((date now) - $started) > ($max_wait_seconds * 1sec) {
      print -e $"⚠ giving up on (($entries | length) - ($settled | length)) still-changing file\(s\); next trigger retries."
      break
    }
    sleep 15sec
  }

  rm -rf $work

  if ($results | is-empty) {
    print "Nothing to import."
    if $stuck { exit 1 }
    return
  }
  print ($results | select item kind artist album imported lidarr)
  let failed_count = ($results | where imported == false | length)
  let ok_count = (($results | length) - $failed_count)
  let unmatched = ($results | where lidarr == "no-match" | length)
  if $unmatched > 0 {
    print $"($unmatched) artist\(s\) not in MusicBrainz — placed for Navidrome only."
  }
  print $"✓ ($ok_count) imported, ($failed_count) quarantined."
  if $failed_count > 0 or $stuck { exit 1 }
}

# --- resolve (read-only diagnostic) -------------------------------------------

# Show which MusicBrainz artists a purchase would be filed under and whether
# each is already in Lidarr. Only GETs are issued, so it is safe to run against
# the live instance.
def "main resolve" [
  credit: string                 # artist credit as Bandcamp shows it
  album: string
  --lidarr-url: string = "http://127.0.0.1:8686"
  --lidarr-config: string = "/data/apps/lidarr/config.xml"  # local config.xml holding the API key
  --lidarr-metadata-profile: string = "Studio Albums + EPs + Singles"
] {
  if not ($lidarr_config | path exists) {
    print -e $"⚠ ($lidarr_config) not found."
    exit 1
  }
  let key = (parse-api-key (open --raw $lidarr_config))
  if $key == null {
    print -e $"⚠ no ApiKey in ($lidarr_config)."
    exit 1
  }
  let ctx = (lidarr-context $lidarr_url $key $lidarr_metadata_profile "" "" "")
  if $ctx == null {
    print -e $"⚠ Lidarr at ($lidarr_url) unavailable \(unreachable or metadata profile missing\)."
    exit 1
  }

  let lookups = (lidarr-lookups $ctx)
  let res = (resolve-release $credit $album $lookups.album $lookups.artist)
  let catalog = (lidarr-get $ctx.url $ctx.key "/artist")
  let report = {
    method: $res.method
    album: ($res.album | if $in == null { null } else { select title foreignAlbumId albumType releaseDate })
    artists: ($res.artists | each {|a|
      let known = ($catalog | where foreignArtistId == $a.foreignArtistId | get -o 0)
      {
        artistName: $a.artistName
        foreignArtistId: $a.foreignArtistId
        in_lidarr: ($known != null)
        lidarr_id: ($known | get -o id)
      }
    })
  }
  print ($report | table --expand)
}
