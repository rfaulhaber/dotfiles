#!/usr/bin/env nu

# Import a batch of Bandcamp purchases into the atlas music library.
#
# Bandcamp hands you one .zip per album. This unzips each, reads the embedded
# tags to derive Artist / Album / Year, previews the plan, and on confirmation
# places every album in /data/music on atlas — the shared directory Navidrome
# streams from and Lidarr manages.
#
# Each release is filed through Lidarr when it can be, falling back one rung at
# a time rather than losing the music. The artist credit and album tag are
# resolved against MusicBrainz through Lidarr's lookups, accepting only exact
# normalized name matches. MusicBrainz's own search stands in for an album
# Lidarr's search misses, and lookups that hit a transient server error are
# retried. Then, in batch mode:
#   album found    Lidarr imports the files onto that album
#   artist found   files go under the artist's Lidarr path as <Album> (<Year>)
#                  and the artist is refreshed
#   nothing found  files go to /data/music/<Artist>/<Album>
# New artists are added UNMONITORED — we already own the music, and monitoring
# would send Lidarr off downloading "missing" albums. Existing artists are never
# modified. Whatever happens, the files end up in the library where Navidrome
# serves them. Every release reports a status (lidarr-imported, artist-only,
# not-in-musicbrainz, error, skipped) and a reason; a Lidarr failure is status
# "error" with the cause, never a lost release. The interactive mode runs from
# another host and only registers the artists; it places files itself at the
# last rung's path.
#
# Lidarr lives behind gluetun on atlas:8686. Its published podman port is
# reachable on the LAN (DNAT happens before the nixos firewall), so the API
# calls go straight to http://atlas:8686 — this keeps artist names with quotes
# (Guns N' Roses) out of any remote shell command line. The API key is read once
# from atlas's config.xml over ssh. A preflight disables the Lidarr branch
# cleanly, with the reason, if the API can't be used.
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
# <watch>/incoming, are staged under <watch>/.work and handed to Lidarr (which
# sees the watch dir as --lidarr-staging-path), the Lidarr key is read from a
# local path, and every dropped file ends up in <watch>/archive or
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

# --- Artist resolution (pure; lookups are injected as closures) ---------------

# Comparison key for names: case, punctuation and spacing differences vanish,
# but accents are kept so "Beyonce" and "Beyoncé" stay distinct. A whole-word
# "and" vanishes like "&" and "+", so "Florence and the Machine" and
# "Florence + the Machine" are one name.
def normalize-name [s: string]: nothing -> string {
  $s
  | str lowercase
  | str replace -a -r '[^\p{L}\p{N}]+' ' '
  | str replace -a -r '\band\b' ' '
  | str replace -a -r '\s+' ' '
  | str trim
}

# Credit separators. & and , split anywhere; dashes and words split only with
# whitespace on both sides, so "Xiu Xiu", "Andrew", "Malcolm X" and "X-Ray Spex"
# stay whole while "David Maranha - Rodrigo Amado" splits.
const CREDIT_SEPARATOR = '(?i)(\s*[&,]\s*|\s+[-–—]\s+|\s+(?:x|feat\.?|ft\.?|and|with)\s+)'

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

# Whether the normalized `name` appears whole in the normalized credit; padding
# with spaces makes the substring test whole-word.
def credit-contains [norm_credit: string, name: string]: nothing -> bool {
  $name != "" and ($" ($norm_credit) " | str contains $" ($name) ")
}

# Lidarr album lookups titled exactly as the release, by an artist the credit
# names, as {foreignArtistId, item} candidates for pick-candidate.
def album-candidates [results: list<any>, norm_credit: string, norm_album: string]: nothing -> list<record> {
  $results
  | where {|r|
    ((normalize-name ($r | get -o title | default "")) == $norm_album) and (credit-contains $norm_credit (normalize-name ($r | get -o artist.artistName | default "")))
  }
  | each {|r| {foreignArtistId: ($r | get -o artist.foreignArtistId | default ""), item: $r} }
}

# Decide which Lidarr artists a release belongs to. Registration only ever
# follows an exact normalized match, so a wrong guess cannot create a bogus
# catalog entry. The records in `artists` are lookup results as Lidarr returned
# them, ready to POST unchanged; the first is the home artist. `catalog` holds
# the foreignArtistIds already in Lidarr, which settle names that several
# MusicBrainz artists share; a name they cannot settle is declined and `notes`
# says so.
#
# Lidarr's text search misses many release groups that MusicBrainz has, recent
# ones especially, while its lookup by MusicBrainz id finds them. So when the
# search yields no album, `mb_album_lookup` (credit, album -> Lidarr album
# lookups) gets a turn before the artist rungs. Its results pass the same exact
# match, and its failure only costs the album rung: the release still resolves
# by artist, with a note.
def resolve-release [
  credit: string
  album: string
  album_lookup: closure
  artist_lookup: closure
  catalog: list<string> = []
  --mb-album-lookup: closure
]: nothing -> record<method: string, album: any, artists: list<any>, notes: list<string>> {
  let norm_credit = (normalize-name $credit)
  let norm_album = (normalize-name $album)
  mut notes = []

  mut album_hits = (album-candidates (do $album_lookup $"($credit) ($album)") $norm_credit $norm_album)
  mut via_mb = false
  if ($album_hits | is-empty) and $mb_album_lookup != null {
    let fallback = (try {
      {hits: (album-candidates (do $mb_album_lookup $credit $album) $norm_credit $norm_album), note: ""}
    } catch {|e|
      {hits: [], note: $"MusicBrainz search failed: ($e.msg)"}
    })
    $album_hits = $fallback.hits
    $via_mb = ($fallback.hits | is-not-empty)
    if $fallback.note != "" { $notes = ($notes | append $fallback.note) }
  }
  let album_hit = (pick-candidate $album_hits $catalog ($album_hits | get -o 0.item.artist.artistName | default $credit))
  if $album_hit.note != "" { $notes = ($notes | append $album_hit.note) }
  if $album_hit.hit != null {
    if $via_mb { $notes = ($notes | append "album found by MusicBrainz search; Lidarr's search missed it") }
    return {method: "album", album: $album_hit.hit, artists: [$album_hit.hit.artist], notes: $notes}
  }

  let whole = (exact-artist (do $artist_lookup $credit) $norm_credit $credit $catalog)
  if $whole.note != "" { $notes = ($notes | append $whole.note) }
  if $whole.hit != null {
    return {method: "artist", album: null, artists: [$whole.hit], notes: $notes}
  }

  mut taken = []
  mut found = []
  for run in (credit-runs $credit) {
    if ($taken | any {|t| $run.start <= $t.end and $t.start <= $run.end }) { continue }
    let part = (exact-artist (do $artist_lookup $run.text) (normalize-name $run.text) $run.text $catalog)
    if $part.note != "" { $notes = ($notes | append $part.note) }
    if $part.hit != null {
      $taken = ($taken | append {start: $run.start, end: $run.end})
      $found = ($found | append {start: $run.start, artist: $part.hit})
    }
  }

  let artists = ($found | sort-by start | get artist | uniq-by foreignArtistId)
  if ($artists | is-empty) {
    {method: "none", album: null, artists: [], notes: $notes}
  } else {
    {method: "split", album: null, artists: $artists, notes: $notes}
  }
}

# The lookup result, among `candidates` ({foreignArtistId, item}), that a name
# resolves to. Candidates sharing a MusicBrainz id are one artist. When several
# distinct artists qualify, the one already in the Lidarr catalog wins, provided
# it is the only one: a wrong artist is worse than none, so otherwise the name
# is declined with a note.
def pick-candidate [candidates: list<record>, catalog: list<string>, name: string]: nothing -> record<hit: any, note: string> {
  let distinct = ($candidates | uniq-by foreignArtistId)
  if ($distinct | length) <= 1 {
    return {hit: ($distinct | get -o 0.item), note: ""}
  }
  let known = ($distinct | where {|c| $c.foreignArtistId in $catalog })
  if ($known | length) == 1 {
    {hit: ($known | get 0.item), note: ""}
  } else {
    {hit: null, note: $"ambiguous: ($distinct | length) MusicBrainz artists named ($name)"}
  }
}

# The artist among lookup results whose normalized name equals `norm`; `name`
# is how the credit reads, for the note.
def exact-artist [results: list<any>, norm: string, name: string, catalog: list<string>]: nothing -> record<hit: any, note: string> {
  let candidates = (
    $results
    | where {|r| (normalize-name ($r | get -o artistName | default "")) == $norm }
    | each {|r| {foreignArtistId: ($r | get -o foreignArtistId | default ""), item: $r} }
  )
  pick-candidate $candidates $catalog $name
}

# --- HTTP retries and MusicBrainz search --------------------------------------

# Waits between attempts of a request that failed transiently.
const RETRY_DELAYS = [2sec 10sec 30sec]

# Whether a failed status is worth asking again. Lidarr relays its metadata
# server's 5xx answers, which come and go within seconds, and MusicBrainz
# answers 503 when it is busy or rate-limiting.
def transient-status [status: int]: nothing -> bool {
  $status == 429 or ($status >= 500 and $status <= 599)
}

# The message an error body carries: Lidarr's `message` or MusicBrainz's `error`.
def response-detail [body: any]: nothing -> string {
  if not ($body | describe | str starts-with "record") { return "" }
  $body | get -o message | default ($body | get -o error) | default "" | into string | str substring 0..200
}

# The body of the first successful response from `request`, a closure making
# one request with `http get --full --allow-errors`. A transient status is asked
# again after each of `delays`; any other failure status, or the last transient
# one, is thrown with `what` and the server's own message. A network error is
# thrown at once, since an unreachable server stays unreachable for the length
# of these waits. `sleep` replaces the wait between attempts.
def with-retries [what: string, request: closure, --delays: list<duration>, --sleep: closure]: nothing -> any {
  let delays = ($delays | default $RETRY_DELAYS)
  let sleep = (if $sleep == null { {|d| sleep $d } } else { $sleep })
  mut attempt = 0
  loop {
    let res = (do $request)
    if $res.status >= 200 and $res.status < 300 { return $res.body }
    if not (transient-status $res.status) or $attempt >= ($delays | length) {
      let tries = (if $attempt > 0 { $" after ($attempt + 1) attempts" } else { "" })
      let detail = (response-detail $res.body)
      error make {msg: $"($what) failed: HTTP ($res.status)($tries)(if $detail == "" { "" } else { $" \(($detail)\)" })"}
    }
    let delay = ($delays | get $attempt)
    dbg $"($what): HTTP ($res.status); retrying in ($delay)"
    do $sleep $delay
    $attempt += 1
  }
}

const MB_URL = "https://musicbrainz.org/ws/2"
# MusicBrainz throttles anonymous user agents harder, so this names the client.
const MB_USER_AGENT = "bandcamp-import/1.0 ( dotfiles )"

# Lucene query for release groups titled `album` whose credit has any word of
# `credit`. normalize-name leaves only letters, digits and spaces, so nothing
# needs escaping. The title stays a phrase, while one credit word is enough,
# since MusicBrainz may write a collaboration differently than Bandcamp does.
# Null when either normalizes to nothing.
def mb-release-group-query [credit: string, album: string]: nothing -> any {
  let title = (normalize-name $album)
  let words = (normalize-name $credit)
  if $title == "" or $words == "" { return null }
  $"releasegroup:\"($title)\" AND artist:\(($words)\)"
}

# MusicBrainz ids of the release groups titled exactly `album` with an artist
# the credit names whole, at most five. `search` takes the query and returns
# MusicBrainz's release-group search response.
def mb-release-group-ids [credit: string, album: string, search: closure]: nothing -> list<string> {
  let query = (mb-release-group-query $credit $album)
  if $query == null { return [] }
  let norm_credit = (normalize-name $credit)
  let norm_album = (normalize-name $album)
  do $search $query
  | get -o "release-groups"
  | default []
  | where {|g|
    let names = ($g | get -o "artist-credit" | default [] | each {|c| [($c | get -o name) ($c | get -o artist.name)] } | flatten | compact)
    ((normalize-name ($g | get -o title | default "")) == $norm_album) and ($names | any {|n| credit-contains $norm_credit (normalize-name $n) })
  }
  | each {|g| $g.id }
  | uniq
  | first 5
}

def mb-search [query: string]: nothing -> any {
  let url = $"($MB_URL)/release-group?(({query: $query, fmt: json, limit: 25} | url build-query))"
  with-retries $"GET ($url)" {
    dbg $"GET ($url)"
    http get --full --allow-errors --max-time 30sec --headers ["User-Agent" $MB_USER_AGENT] $url
  }
}

# --- Lidarr API (called from this host against http://atlas:8686) -------------

def parse-api-key [xml: string]: nothing -> any {
  let m = ($xml | parse -r '<ApiKey>(?<k>[^<]+)</ApiKey>')
  if ($m | is-empty) { null } else { $m | first | get k }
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

# A Lidarr lookup, retried through transient failures of the metadata server
# Lidarr forwards it to.
def lidarr-lookup [ctx: record, path: string]: nothing -> any {
  let url = $"($ctx.url)/api/v1($path)"
  with-retries $"GET ($url)" {
    dbg $"GET ($url)"
    http get --full --allow-errors --max-time 30sec --headers ["X-Api-Key" $ctx.key] $url
  }
}

# Resolve the root folder / profile ids the add-artist call needs, and carry
# the host<->container path pairs that to-container/to-host translate. The
# metadata profile is matched by exact name: a wrong profile would silently
# change which albums Lidarr keeps for every artist added. Any API failure or a
# missing profile comes back as {error: <reason>} rather than a context, so
# callers can place files without Lidarr and say why.
def lidarr-context [
  url: string
  key: string
  profile: string
  music_root: string
  watch_dir: string
  staging_path: string
]: nothing -> record {
  try {
    let profiles = (lidarr-get $url $key "/metadataprofile" --max-time 30sec)
    let hit = ($profiles | where name == $profile | get -o 0)
    if $hit == null {
      return {error: $"Lidarr metadata profile '($profile)' not found; available: ($profiles | get name | str join ', ')"}
    }
    let ctx = {
      url: $url
      key: $key
      root: (lidarr-get $url $key "/rootfolder" --max-time 30sec | first | get path)
      qid: (lidarr-get $url $key "/qualityprofile" --max-time 30sec | first | get id)
      mid: $hit.id
      profile: $profile
      music_root: $music_root
      watch_dir: $watch_dir
      staging_path: $staging_path
    }
    dbg $"Lidarr context: root ($ctx.root), quality ($ctx.qid), metadata ($ctx.mid) \(($profile)\)"
    $ctx
  } catch {|e|
    dbg $"Lidarr preflight error: ($e.msg)"
    {error: $"Lidarr API at ($url) unreachable or unusable: ($e.msg)"}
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
# `mb_album` finds the release groups through MusicBrainz's own search, then
# looks each up in Lidarr by id.
def lidarr-lookups [ctx: record]: nothing -> record<album: closure, artist: closure, mb_album: closure> {
  let lookup = {|path, term| lidarr-lookup $ctx $"($path)?(({term: $term} | url build-query))" }
  {
    album: {|term| do $lookup "/album/lookup" $term }
    artist: {|term| do $lookup "/artist/lookup" $term }
    mb_album: {|credit, album|
      mb-release-group-ids $credit $album {|query| mb-search $query }
      | each {|id| do $lookup "/album/lookup" $"lidarr:($id)" }
      | flatten
    }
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

# Queue a rescan of the artist and, unless `no_wait`, wait for it. One that
# outlasts the wait is not an error; the caller just may not find the album yet.
def lidarr-refresh-artist [ctx: record, artist_id: int, --no-wait] {
  dbg $"RefreshArtist artist id ($artist_id)"
  let cmd = (lidarr-post $ctx.url $ctx.key "/command" { name: "RefreshArtist", artistId: $artist_id } --max-time 2min)
  if not $no_wait {
    let done = (lidarr-wait $ctx $cmd.id 5min)
    dbg $"RefreshArtist finished: ($done.status) ($done.result)"
  }
}

# Add the lookup candidate unmonitored unless its MusicBrainz id is already in
# the catalog (existing artists are never modified). A new artist is refreshed
# so its albums exist, and waited on unless `no_wait`. With `no_wait` an
# existing artist is refreshed too, for callers that placed files under it
# already; otherwise it is left alone, since a refresh is only worth waiting for
# when a missing album calls for one.
def lidarr-ensure-artist [ctx: record, cand: record, --no-wait]: nothing -> record<artist: record, added: bool> {
  let existing = (lidarr-get $ctx.url $ctx.key "/artist" --max-time 30sec | where foreignArtistId == $cand.foreignArtistId | get -o 0)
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
    lidarr-post $ctx.url $ctx.key "/artist" $body --max-time 2min
  })

  if $existing == null or $no_wait {
    lidarr-refresh-artist $ctx $artist.id --no-wait=$no_wait
  }
  {artist: $artist, added: ($existing == null)}
}

# The library album with this MusicBrainz release-group id, or null if the
# artist's refresh hasn't produced it (or the metadata profile filtered it).
def lidarr-library-album [ctx: record, artist_id: int, foreign_album_id: string]: nothing -> any {
  lidarr-get $ctx.url $ctx.key $"/album?artistId=($artist_id)" --max-time 30sec
  | where foreignAlbumId == $foreign_album_id
  | get -o 0
}

# --- Filing a release (import decisions and placement) ------------------------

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
#
# `error` is true when an HTTP call failed or the command ended failed, aborted,
# cancelled or orphaned, as opposed to Lidarr declining to match any file.
# `api` replaces the HTTP calls.
def lidarr-import-release [
  ctx: record
  staged: string
  artist_id: int
  album_id: int
  --api: record<get: closure, post: closure, wait: closure>
]: nothing -> record<imported: int, reasons: list<string>, settled: bool, error: bool> {
  let api = (if $api == null { lidarr-api $ctx } else { $api })

  let plan = (try {
    let query = ({folder: (to-container $ctx $staged), artistId: $artist_id, filterExistingFiles: false} | url build-query)
    let found = (do $api.get $"/manualimport?($query)" 2min)
    if ($found | is-empty) {
      return {imported: 0, reasons: [$"Lidarr found no importable files in the staged folder; it may not see ($ctx.staging_path), a mount problem"], settled: true, error: false}
    }

    # albumReleaseId stays out of the update: the identification reports 0 for
    # a file it matched to no release, and echoing that back makes Lidarr look
    # up release 0 and fail the whole request. Left out, Lidarr picks the
    # release from the forced album, and the response carries the one it chose.
    let update = (
      $found
      | each {|i| {id: $i.id, path: $i.path, artistId: $artist_id, albumId: $album_id, quality: $i.quality, replaceExistingFiles: false} }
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
      error: false
    }
  } catch {|e|
    dbg $"lidarr-import-release error: ($e.msg)"
    {files: [], hosts: [], reasons: [$"Lidarr import failed: ($e.msg)"], error: true}
  })
  if ($plan.files | is-empty) { return {imported: 0, reasons: $plan.reasons, settled: true, error: $plan.error} }

  dbg $"ManualImport ($plan.files | length) file\(s\) onto album id ($album_id)"
  let run = (try {
    let cmd = (do $api.post "/command" {name: "ManualImport", importMode: "Move", replaceExistingFiles: false, files: $plan.files} 30sec)
    let done = (do $api.wait $cmd.id 10min)
    {
      settled: ($done.status != "timeout")
      reasons: (if $done.status == "completed" and $done.result == "successful" { [] } else { [$"import command ($done.status)/($done.result)"] })
      error: ($done.status in [failed aborted cancelled orphaned])
    }
  } catch {|e|
    dbg $"lidarr-import-release command error: ($e.msg)"
    {settled: false, reasons: [$"Lidarr import command failed: ($e.msg)"], error: true}
  })

  {
    imported: ($plan.hosts | where {|h| not ($h | path exists) } | length)
    reasons: ($plan.reasons ++ $run.reasons)
    settled: $run.settled
    error: $run.error
  }
}

# Copy a directory's contents to `target`, creating the parents. Reports
# failure to the caller, which decides whether that is fatal; rsync's own
# complaint goes to stderr because the bool can't carry it.
def place-files [src: string, target: string]: nothing -> bool {
  let res = (^rsync -a --mkpath $"($src)/" $"($target)/" | complete)
  if $res.exit_code != 0 {
    print -e $"rsync to ($target) failed: ($res.stderr | str trim | str substring 0..120)"
  }
  $res.exit_code == 0
}

# Where a release goes when Lidarr has no artist to file it under.
def legacy-target [music_root: string, row: record]: nothing -> string {
  $"($music_root)/($row.artist)/($row.album)"
}

# The folder name Lidarr itself would give an album, so placed files read the
# same as imported ones; the year is left off when the tags had none.
def album-folder [album: string, year: string]: nothing -> string {
  if $year == "" { $album } else { $"($album) \(($year)\)" }
}

def join-reasons [reasons: list<string>]: nothing -> string {
  $reasons | where {|r| $r != "" } | uniq | str join "; "
}

def has-audio [dir: string]: nothing -> bool {
  if not ($dir | path exists) { return false }
  do { cd $dir; glob "**/*" --no-dir }
  | any {|p| ($p | path parse | get extension | str lowercase) in $AUDIO_EXTS }
}

# Status for a release whose album went through Lidarr's import. Anything still
# in staging afterwards (bonus tracks, files Lidarr refused) is placed beside
# the album by the caller, which makes the release artist-only. A failed Lidarr
# call outranks both: the release is "error" whatever was salvaged.
def import-outcome [imported: int, leftover: bool, error: bool, reasons: list<string>]: nothing -> record<status: string, reason: string> {
  let note = (if $imported > 0 and $leftover { [$"Lidarr imported ($imported) file\(s\); the rest were placed beside the album"] } else { [] })
  {
    status: (if $error { "error" } else if $leftover { "artist-only" } else { "lidarr-imported" })
    reason: (join-reasons ($note ++ $reasons))
  }
}

# Lidarr imports no extra files (cover art, booklets), and the staging copy is
# deleted once the release settles, so what is left there is copied into the
# folder Lidarr filed the album in, found from one of its track files. Returns
# the reason the copy failed, or "": the album is already in the library, so a
# failure here is reported rather than thrown. `get` replaces the HTTP call.
def copy-extras [ctx: record, album_id: int, staged: string, --get: closure]: nothing -> string {
  let remaining = (if ($staged | path exists) { do { cd $staged; glob "**/*" --no-dir } } else { [] })
  if ($remaining | is-empty) { return "" }

  let get = (if $get == null { {|path, max_time| lidarr-get $ctx.url $ctx.key $path --max-time $max_time } } else { $get })
  try {
    let first = (do $get $"/trackfile?albumId=($album_id)" 30sec | get -o 0.path)
    if $first == null { error make {msg: "Lidarr lists no track files for the album"} }
    let folder = (to-host $ctx ($first | path dirname))
    let res = (^rsync -a --ignore-existing $"($staged)/" $"($folder)/" | complete)
    if $res.exit_code != 0 { error make {msg: $"rsync to ($folder) failed: ($res.stderr | str trim | str substring 0..120)"} }
    ""
  } catch {|e|
    $"extras not copied: ($e.msg)"
  }
}

# Reported when Lidarr may still be moving a staged release. Its files are then
# neither placed nor deleted, so the original in failed/ is the only dependable copy.
const UNSETTLED_REASON = "Lidarr import did not finish — check Lidarr's activity, then re-drop the original from failed/"

# Ensure each artist `resolve-release` found exists in Lidarr. A failure on one
# is recorded in `problems` and leaves the others to proceed. `ensured` keeps
# resolution order, so its first element is the home artist unless that one
# failed.
def ensure-artists [ctx: record, artists: list<any>, --no-wait]: nothing -> record<ensured: list<any>, problems: list<string>> {
  let attempts = (
    $artists
    | each {|cand|
      try {
        {ok: (lidarr-ensure-artist $ctx $cand --no-wait=$no_wait), problem: null}
      } catch {|e|
        dbg $"lidarr-ensure-artist error: ($e.msg)"
        {ok: null, problem: $"registering '($cand.artistName)' failed: ($e.msg)"}
      }
    }
  )
  {
    ensured: ($attempts | where ok != null | get ok)
    problems: ($attempts | where problem != null | get problem)
  }
}

# The album searches resolve-release runs, as {album, mb}. An `album_lookup`
# override replaces the album search and turns off the MusicBrainz one: singles
# filed under the generic "Singles" album have nothing to match, and a
# MusicBrainz search would find some artist's real "Singles" compilation.
def album-searches [lookups: record, album_lookup: any]: nothing -> record {
  if $album_lookup == null {
    {album: $lookups.album, mb: $lookups.mb_album}
  } else {
    {album: $album_lookup, mb: null}
  }
}

# Resolve a release to Lidarr artists and register them. Throws when a lookup
# fails; callers decide what a lookup failure means for the release.
# `album_lookup` overrides the album searches (see album-searches). `no_wait` is
# passed to lidarr-ensure-artist.
def resolve-and-ensure [ctx: record, row: record, album_lookup: any, --no-wait]: nothing -> record {
  let lookups = (lidarr-lookups $ctx)
  let searches = (album-searches $lookups $album_lookup)
  let catalog = (lidarr-get $ctx.url $ctx.key "/artist" --max-time 30sec | get foreignArtistId)
  let res = (resolve-release $row.artist $row.album $searches.album $lookups.artist $catalog --mb-album-lookup $searches.mb)
  dbg $"resolved '($row.artist)' / '($row.album)' via ($res.method): ($res.artists | length) artist\(s\)"
  {res: $res} | merge (ensure-artists $ctx $res.artists --no-wait=$no_wait)
}

# A result for a release whose files were put at `target`; a failed placement
# turns the status into "error" and reports `placed: false` so the caller
# quarantines the original instead of archiving it.
def place-result [status: string, reason: string, staged: string, target: string]: nothing -> record {
  let placed = (place-files $staged $target)
  {
    status: (if $placed { $status } else { "error" })
    reason: (if $placed { $reason } else { join-reasons [$reason $"placing files at ($target) failed"] })
    target: $target
    placed: $placed
    settled: true
  }
}

# File one staged release, as far as Lidarr allows. `ctx` is null when Lidarr is
# disabled (status "skipped"), {error} when its preflight failed (status
# "error"), otherwise a context. The ladder, from best to worst:
#   album found      Lidarr imports the staged files onto that album
#   artist found     files go under the artist's Lidarr path, then it is refreshed
#   nothing found    files go to <music_root>/<artist>/<album>
# A failed import still places the files under the artist's Lidarr path. Any
# other Lidarr fault places them as if nothing was found, with status "error",
# so it never costs a release its place in the library.
#
# `placed` is false when the files are not in the library (the caller must not
# archive the original); `settled` is false when Lidarr may still be moving the
# staged files (the caller must leave them alone). `album_lookup` is passed
# through to resolve-and-ensure.
def register-and-place [
  ctx: any
  row: record                    # artist, album, year
  staged: string
  music_root: string
  --album-lookup: closure
]: nothing -> record<status: string, reason: string, target: string, placed: bool, settled: bool> {
  let legacy = (legacy-target $music_root $row)
  if $ctx == null { return (place-result "skipped" "" $staged $legacy) }
  let unavailable = ($ctx | get -o error)
  if $unavailable != null { return (place-result "error" $unavailable $staged $legacy) }

  try {
    let found = (resolve-and-ensure $ctx $row $album_lookup)
    let notes = $found.res.notes
    if $found.res.method == "none" { return (place-result "not-in-musicbrainz" (join-reasons $notes) $staged $legacy) }

    let home = ($found.ensured | get -o 0)
    if $home == null { return (place-result "error" (join-reasons $found.problems) $staged $legacy) }

    mut reasons = ($notes ++ $found.problems)
    mut imported = 0
    mut import_error = false
    mut library_album: any = null
    if $found.res.method == "album" {
      let lookup_album = $found.res.album
      $library_album = (lidarr-library-album $ctx $home.artist.id $lookup_album.foreignAlbumId)
      # A new artist was refreshed and waited on when it was added; an existing
      # one is only worth a refresh when its album is not in the library yet.
      if $library_album == null and not $home.added {
        lidarr-refresh-artist $ctx $home.artist.id
        $library_album = (lidarr-library-album $ctx $home.artist.id $lookup_album.foreignAlbumId)
      }
      let verdict = (decide-library-album $lookup_album $library_album (if $home.added { $ctx.profile } else { "" }))
      if $verdict.ok {
        let imp = (lidarr-import-release $ctx $staged $home.artist.id $library_album.id)
        if not $imp.settled {
          return {status: "error", reason: $UNSETTLED_REASON, target: "", placed: false, settled: false}
        }
        $imported = $imp.imported
        $import_error = $imp.error
        $reasons = ($reasons ++ $imp.reasons)
      } else {
        $reasons = ($reasons | append $verdict.reason)
      }
    }

    let leftover = (has-audio $staged)
    let outcome = (import-outcome $imported $leftover $import_error $reasons)
    if not $leftover {
      let extras = (if $imported > 0 { copy-extras $ctx $library_album.id $staged } else { "" })
      return {status: $outcome.status, reason: (join-reasons [$outcome.reason $extras]), target: "", placed: true, settled: true}
    }

    # Named as Lidarr would name the album when it is in the library, so a later
    # import or rescan sees one folder rather than two.
    let folder = (if $library_album == null {
      {album: $row.album, year: $row.year}
    } else {
      let year = (four-digit-year ($library_album | get -o releaseDate | default ""))
      {album: (sanitize $library_album.title), year: (if $year == "" { $row.year } else { $year })}
    })
    let artist_dir = (to-host $ctx $home.artist.path)
    let placed = (place-result $outcome.status $outcome.reason $staged ($artist_dir | path join (album-folder $folder.album $folder.year)))
    if not $placed.placed { return $placed }
    let refresh = (try {
      lidarr-post $ctx.url $ctx.key "/command" {name: "RefreshArtist", artistId: $home.artist.id} --max-time 30sec | ignore
      ""
    } catch {|e|
      $"RefreshArtist failed: ($e.msg)"
    })
    $placed | update reason (join-reasons [$placed.reason $refresh])
  } catch {|e|
    dbg $"register-and-place error: ($e.msg)"
    let reason = $"Lidarr error: ($e.msg)"
    if (has-audio $staged) {
      place-result "error" $reason $staged $legacy
    } else {
      {status: "error", reason: $reason, target: "", placed: true, settled: true}
    }
  }
}

# Interactive mode's registration: the files are placed over ssh by the caller,
# so this only makes sure the release's artists are in Lidarr. Never throws.
def register-artists [ctx: any, row: record]: nothing -> record<status: string, reason: string> {
  if $ctx == null { return {status: "skipped", reason: ""} }
  let unavailable = ($ctx | get -o error)
  if $unavailable != null { return {status: "error", reason: $unavailable} }

  try {
    let found = (resolve-and-ensure $ctx $row null --no-wait)
    if $found.res.method == "none" {
      {status: "not-in-musicbrainz", reason: (join-reasons $found.res.notes)}
    } else if ($found.ensured | is-empty) {
      {status: "error", reason: (join-reasons $found.problems)}
    } else {
      {status: "artist-only", reason: (join-reasons ($found.res.notes ++ $found.problems))}
    }
  } catch {|e|
    dbg $"register-artists error: ($e.msg)"
    {status: "error", reason: $"Lidarr error: ($e.msg)"}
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
      {error: $"couldn't read the Lidarr API key from ($host)"}
    } else {
      lidarr-context $lidarr_url $key $lidarr_metadata_profile $music_root "" ""
    }
  })
  let preflight = ($lidarr | get -o error)
  if $preflight != null {
    print -e $"(ansi yellow)⚠ ($preflight); registering nothing.(ansi reset)"
  }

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

        # Registering an artist whose files didn't land would catalog music that
        # isn't there, so gate it on a successful transfer.
        let reg = (if $transferred {
          register-artists $lidarr $a
        } else {
          {status: "error", reason: "transfer failed"}
        })
        { artist: $a.artist, album: $a.album, transferred: $transferred, status: $reg.status, reason: $reg.reason }
      }
  )

  rm -rf $work

  print ($results)
  let ok = ($results | where transferred)
  let failed = ($results | where not transferred)
  for r in ($results | where reason != "") {
    print -e $"(ansi yellow)($r.artist) — ($r.album): ($r.reason)(ansi reset)"
  }
  let unmatched = ($results | where status == "not-in-musicbrainz")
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

# A fresh directory under the batch's scratch space. A release whose Lidarr
# import never settled keeps its staged files, so a name derived from the item
# (or from a counter that restarts each pass) could hand those files to the next
# release.
def staging-dir [work: string]: nothing -> string {
  mktemp -d --tmpdir-path $work stage.XXXXXX
}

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
  lidarr: any
]: nothing -> record {
  let name = ($zip_path | path basename)
  let failure = {|reason, extra|
    quarantine $zip_path $failed_dir $reason
    { item: $name, kind: "zip", artist: null, album: null, imported: false, status: "error", reason: $reason } | merge $extra
  }

  # A truncated upload eventually settles (its mtime stops moving) but fails
  # the integrity test; quarantining it here is what terminates the retry loop.
  let test = (^unzip -qq -t $zip_path | complete)
  if $test.exit_code != 0 {
    return (do $failure "corrupt or truncated zip" {})
  }

  # The stem is kept as the leaf: describe-album falls back to it when tags are thin.
  let slot = (staging-dir $work)
  let dest = ($slot | path join ($name | str replace -r '(?i)\.zip$' ''))
  mkdir $dest
  let ext = (^unzip -q -o $zip_path -d $dest | complete)
  if $ext.exit_code != 0 {
    rm -rf $slot
    return (do $failure "extraction failed" {})
  }

  let row = (describe-album $dest)
  if $row == null {
    rm -rf $slot
    return (do $failure "no audio files inside" {})
  }

  print $"→ ($row.artist) — ($row.album) \(($row.tracks) tracks\)"
  let res = (register-and-place $lidarr $row $row.src $music_root)
  dbg $"($name): ($res.status) -> ($res.target)"
  # Lidarr may still be moving the staged files, so they stay until the batch's
  # own cleanup.
  if $res.settled { rm -rf $slot }
  let outcome = {artist: $row.artist, album: $row.album}
  if not $res.placed {
    return (do $failure $res.reason $outcome)
  }

  mv $zip_path (unique-dest $archive_dir $name)
  { item: $name, kind: "zip", artist: $row.artist, album: $row.album, imported: true, status: $res.status, reason: $res.reason }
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
# before filing so several singles bought off the same release are resolved
# once and land in one directory, not one-by-one. Each group is copied into a
# staging folder first: Lidarr moves the files it imports, and the originals
# still have to reach archive/ (or failed/). Like import-one, every path out of
# here moves each file out of incoming/.
def import-singles [
  files: list<string>            # absolute paths of settled loose audio files
  work: string
  failed_dir: string
  archive_dir: string
  music_root: string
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
    let members = $g.members
    let staged = (staging-dir $work)
    try {
      import-single-group $members $staged $failed_dir $archive_dir $music_root $lidarr
    } catch {|e|
      let reason = $"unexpected error: ($e.msg | str substring 0..120)"
      $members | each {|m|
        if ($m.path | path exists) { quarantine $m.path $failed_dir $reason }
        { item: ($m.path | path basename), kind: "single", artist: $m.artist, album: $m.album, imported: false, status: "error", reason: $reason }
      }
    }
  }
  | flatten
}

# One Artist/Album group of loose tracks. The staging copy is only deleted once
# Lidarr is known to be done with it.
def import-single-group [
  members: list<record>
  staged: string
  failed_dir: string
  archive_dir: string
  music_root: string
  lidarr: any
]: nothing -> list<record> {
  let lead = ($members | first)
  print $"→ ($lead.artist) — ($lead.album) \(($members | length) single\(s\)\)"

  for m in $members { cp $m.path $staged }

  let row = {artist: $lead.artist, album: $lead.album, year: ""}
  let res = (if $lead.album == $SINGLES_ALBUM {
    # A tagless single's "Singles" album names nothing a search could match.
    register-and-place $lidarr $row $staged $music_root --album-lookup {|term| [] }
  } else {
    register-and-place $lidarr $row $staged $music_root
  })
  dbg $"($lead.artist) / ($lead.album): ($res.status) -> ($res.target)"
  if $res.settled { rm -rf $staged }

  $members | each {|m|
    let base = {item: ($m.path | path basename), kind: "single", artist: $m.artist, album: $m.album}
    if $res.placed {
      mv $m.path (unique-dest $archive_dir ($m.path | path basename))
      $base | merge {imported: true, status: $res.status, reason: $res.reason}
    } else {
      quarantine $m.path $failed_dir $res.reason
      $base | merge {imported: false, status: $res.status, reason: $res.reason}
    }
  }
}

# The Lidarr context for a batch run: null only under --no-lidarr, and {error}
# when the preflight fails, so every release reports why it was filed without
# Lidarr.
def batch-lidarr-context [
  no_lidarr: bool
  config: string
  url: string
  profile: string
  music_root: string
  watch_dir: string
  staging_path: string
]: nothing -> any {
  if $no_lidarr { return null }
  if not ($config | path exists) { return {error: $"($config) not found"} }
  let key = (parse-api-key (open --raw $config))
  if $key == null { return {error: $"no ApiKey in ($config)"} }
  dbg $"API key read from ($config): length ($key | str length)"
  lidarr-context $url $key $profile $music_root $watch_dir $staging_path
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

  let preflight = {||
    batch-lidarr-context $no_lidarr $lidarr_config $lidarr_url $lidarr_metadata_profile $music_root $watch_dir $lidarr_staging_path
  }
  mut lidarr = (do $preflight)
  let failure = ($lidarr | get -o error)
  if $failure != null {
    print -e $"⚠ ($failure); importing without Lidarr."
  }

  let started = (date now)
  mut results = []
  mut stuck = false
  mut pass = 0
  loop {
    let entries = (ls $incoming)
    if ($entries | is-empty) { break }

    # A run can outlast a Lidarr outage, so a failed preflight is retried on
    # every later pass rather than costing the whole run its Lidarr import.
    if $pass > 0 and ($lidarr | get -o error) != null {
      $lidarr = (do $preflight)
      if ($lidarr | get -o error) == null { print "Lidarr is reachable again; importing through it." }
    }
    $pass += 1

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
        import-one $z.name $work $failed_dir $archive_dir $music_root $lidarr
      } catch {|e|
        let reason = $"unexpected error: ($e.msg | str substring 0..120)"
        if ($z.name | path exists) {
          quarantine $z.name $failed_dir $reason
        }
        { item: ($z.name | path basename), kind: "zip", artist: null, album: null, imported: false, status: "error", reason: $reason }
      })
      $results = ($results | append $row)
    }

    # Singles go in one call so tracks from the same release are grouped
    # before transfer rather than raced into the directory one at a time.
    let singles = ($ready | where kind == "single" | get name)
    if ($singles | is-not-empty) {
      let rows = (try {
        import-singles $singles $work $failed_dir $archive_dir $music_root $lidarr
      } catch {|e|
        let reason = $"unexpected error: ($e.msg | str substring 0..120)"
        $singles | each {|f|
          if ($f | path exists) {
            quarantine $f $failed_dir $reason
          }
          { item: ($f | path basename), kind: "single", artist: null, album: null, imported: false, status: "error", reason: $reason }
        }
      })
      $results = ($results | append $rows)
    }

    for o in ($ready | where kind == "other") {
      quarantine $o.name $failed_dir "no importer for this file type"
      $results = ($results | append { item: ($o.name | path basename), kind: "other", artist: null, album: null, imported: false, status: "error", reason: "no importer for this file type" })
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
  print ($results | select item kind artist album imported status reason)
  # A reason is too long for a table cell; the journal gets each one whole.
  for r in ($results | where reason != "") {
    print -e $"($r.item): ($r.status) — ($r.reason)"
  }
  let failed_count = ($results | where imported == false | length)
  let ok_count = (($results | length) - $failed_count)
  let by_status = ($results | get status | uniq --count | each {|c| $"($c.count) ($c.value)" } | str join ", ")
  print $"✓ ($ok_count) imported, ($failed_count) quarantined \(($by_status)\)."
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
  let unavailable = ($ctx | get -o error)
  if $unavailable != null {
    print -e $"⚠ ($unavailable)"
    exit 1
  }

  let lookups = (lidarr-lookups $ctx)
  let catalog = (lidarr-get $ctx.url $ctx.key "/artist" --max-time 30sec)
  let res = (resolve-release $credit $album $lookups.album $lookups.artist ($catalog | get foreignArtistId) --mb-album-lookup $lookups.mb_album)
  let report = {
    method: $res.method
    notes: $res.notes
    album: ($res.album | if $in == null { null } else { select -o title foreignAlbumId albumType releaseDate })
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
