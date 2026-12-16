#!/usr/bin/env nu
# Exercises the pure resolution helpers in bandcamp-import.nu. Lookup results
# are canned closures, so nothing here touches Lidarr or the network.
#
#   nu bin/tests/bandcamp-import.nu
use std/assert

let script = ($env.CURRENT_FILE | path dirname | path dirname | path join bandcamp-import.nu)

# Sourcing defines `main` without running it, so each expression sees the
# script's private helpers.
def call [expr: string]: nothing -> any {
  ^nu -c $"source '($script)'; ($expr) | to nuon" | from nuon
}

# Whether the expression errors; `complete` keeps the child's stderr off the test output.
def fails [expr: string]: nothing -> bool {
  (^nu -c $"source '($script)'; ($expr)" | complete).exit_code != 0
}

def names [res: record]: nothing -> list<string> {
  $res.artists | get artistName
}

print "normalize-name collapses punctuation runs and whitespace"
assert equal (call 'normalize-name "Sylvia Meyer &  Lila Tirando a Violeta"') "sylvia meyer lila tirando a violeta"

print "normalize-name ignores trailing punctuation and keeps non-Latin letters"
assert equal (call 'normalize-name "WHY?"') (call 'normalize-name "WHY!"')
assert equal (call 'normalize-name "Молчат Дома"') "молчат дома"

print "normalize-name drops a whole-word and like & and +, but not an and inside a word"
assert equal (call 'normalize-name "Florence and the Machine"') (call 'normalize-name "Florence + the Machine"')
assert equal (call 'normalize-name "Florence AND the Machine"') (call 'normalize-name "Florence & the Machine"')
assert equal (call 'normalize-name "Sandy Andrews"') "sandy andrews"

print "credit-groupings lists longest runs first, then left to right, without the whole credit"
assert equal (call 'credit-groupings "A & B, C"') ["A & B" "B, C" "A" "B" "C"]

print "credit-groupings never splits inside a word"
assert equal (call 'credit-groupings "Xiu Xiu"') []
assert equal (call 'credit-groupings "Andrew Bird"') []

print "credit-groupings treats separators case-insensitively and x only as a standalone word"
assert equal (call 'credit-groupings "A X B"') ["A" "B"]
assert equal (call 'credit-groupings "A FEAT. B"') ["A" "B"]

print "credit-groupings splits on a dash with whitespace on both sides, but not on a hyphen inside a name"
assert equal (call 'credit-groupings "David Maranha - Rodrigo Amado"') ["David Maranha" "Rodrigo Amado"]
assert equal (call 'credit-groupings "A – B"') ["A" "B"]
assert equal (call 'credit-groupings "X-Ray Spex"') []
assert equal (call 'credit-groupings "A -B"') []

print "credit-groupings treats a credit with an empty part as unsplittable"
assert equal (call 'credit-groupings "A &"') []
assert equal (call 'credit-groupings "& B"') []
assert equal (call 'credit-groupings "A && B"') []

let none_fx = '{|term| [] }'

print "an album match yields that album and its artist"
let album_fx = '{|term| {"Howie Lee BANKERS": [{title: "Bankers", artist: {artistName: "Howie Lee", foreignArtistId: "hl"}}]} | get -o $term | default [] }'
let res = (call $"resolve-release 'Howie Lee' 'BANKERS' ($album_fx) ($none_fx)")
assert equal $res.method "album"
assert equal (names $res) ["Howie Lee"]
assert equal $res.album.title "Bankers"

print "an album whose title differs is rejected and the credit falls through to the artist"
let album_fx = '{|term| {"Sun Dew Gold Sun, Dew, Gold Arise (Part 1)": [{title: "Sun Dew Gold", artist: {artistName: "Sun Dew Gold", foreignArtistId: "sdg"}}]} | get -o $term | default [] }'
let artist_fx = '{|term| {"Sun Dew Gold": [{artistName: "Sun Dew Gold", foreignArtistId: "sdg"}]} | get -o $term | default [] }'
let res = (call $"resolve-release 'Sun Dew Gold' 'Sun, Dew, Gold Arise \(Part 1\)' ($album_fx) ($artist_fx)")
assert equal $res.method "artist"
assert equal $res.album null

print "an album by an artist absent from the credit is rejected"
let album_fx = '{|term| {"Howie Lee BANKERS": [{title: "Bankers", artist: {artistName: "Someone Else", foreignArtistId: "se"}}]} | get -o $term | default [] }'
let res = (call $"resolve-release 'Howie Lee' 'BANKERS' ($album_fx) ($none_fx)")
assert equal $res.method "none"

print "the whole credit matches exactly before any split is tried"
let artist_fx = '{|term| {"Echo & the Bunnymen": [{artistName: "Echo & the Bunnymen", foreignArtistId: "eb"}], "Echo": [{artistName: "Echo", foreignArtistId: "e"}]} | get -o $term | default [] }'
let res = (call $"resolve-release 'Echo & the Bunnymen' 'Ocean Rain' ($none_fx) ($artist_fx)")
assert equal $res.method "artist"
assert equal (names $res) ["Echo & the Bunnymen"]
assert equal $res.album null

print "a collaboration splits into its parts in credit order"
let artist_fx = '{|term| {"Sylvia Meyer": [{artistName: "Sylvia Meyer", foreignArtistId: "sm"}], "Lila Tirando a Violeta": [{artistName: "Lila Tirando a Violeta", foreignArtistId: "ltv"}]} | get -o $term | default [] }'
let res = (call $"resolve-release 'Sylvia Meyer &  Lila Tirando a Violeta' 'Cierra los Ojos' ($none_fx) ($artist_fx)")
assert equal $res.method "split"
assert equal (names $res) ["Sylvia Meyer" "Lila Tirando a Violeta"]

print "an accepted grouping excludes the shorter groupings that overlap it"
let artist_fx = '{|term| {"Hall & Oates": [{artistName: "Hall & Oates", foreignArtistId: "ho"}], "Hall": [{artistName: "Hall", foreignArtistId: "h"}], "Someone": [{artistName: "Someone", foreignArtistId: "s"}]} | get -o $term | default [] }'
let res = (call $"resolve-release 'Hall & Oates & Someone' 'X' ($none_fx) ($artist_fx)")
assert equal $res.method "split"
assert equal (names $res) ["Hall & Oates" "Someone"]

print "a part is accepted only on an exact normalized match"
let artist_fx = '{|term| {"Lila": [{artistName: "Lila Downs", foreignArtistId: "ld"}]} | get -o $term | default [] }'
let res = (call $"resolve-release 'Lila & Pat' 'X' ($none_fx) ($artist_fx)")
assert equal $res.method "none"

print "a separator word at the edge of a credit or beside a hyphen never leaves a fragment to register"
for case in [["X Ambassadors" "Ambassadors"] ["Malcolm X" "Malcolm"] ["X-Ray Spex" "Ray Spex"]] {
  let artist_fx = $'{|term| {"($case.1)": [{artistName: "($case.1)", foreignArtistId: "f"}]} | get -o $term | default [] }'
  let res = (call $"resolve-release '($case.0)' 'X' ($none_fx) ($artist_fx)")
  assert equal $res.method "none" $"($case.0) should not resolve to a fragment"
}

print "no match returns none with no artists"
let res = (call $"resolve-release 'Nobody' 'Nothing' ($none_fx) ($none_fx)")
assert equal $res.method "none"
assert equal $res.artists []
assert equal $res.album null

print "a credit written with and resolves to the artist spelled with a plus rather than splitting"
let artist_fx = '{|term| {"Florence and the Machine": [{artistName: "Florence + the Machine", foreignArtistId: "fm"}], "Florence": [{artistName: "Florence", foreignArtistId: "f"}]} | get -o $term | default [] }'
let res = (call $"resolve-release 'Florence and the Machine' 'Lungs' ($none_fx) ($artist_fx)")
assert equal $res.method "artist"
assert equal (names $res) ["Florence + the Machine"]

let moss_fx = '{|term| {"Moss": [{artistName: "Moss", foreignArtistId: "m1"}, {artistName: "Moss", foreignArtistId: "m2"}]} | get -o $term | default [] }'

print "two MusicBrainz artists with one name, neither in the catalog, are declined with a note"
let res = (call $"resolve-release 'Moss' 'Cries' ($none_fx) ($moss_fx)")
assert equal $res.method "none"
assert equal $res.notes ["ambiguous: 2 MusicBrainz artists named Moss"]

print "of two artists sharing a name, the one already in the catalog is picked"
let res = (call $"resolve-release 'Moss' 'Cries' ($none_fx) ($moss_fx) ['m2']")
assert equal $res.method "artist"
assert equal ($res.artists | get foreignArtistId) ["m2"]
assert equal $res.notes []

print "two artists sharing a name that are both in the catalog are still declined"
let res = (call $"resolve-release 'Moss' 'Cries' ($none_fx) ($moss_fx) ['m1' 'm2']")
assert equal $res.method "none"
assert equal $res.notes ["ambiguous: 2 MusicBrainz artists named Moss"]

print "results sharing a MusicBrainz id are one artist, not an ambiguity"
let dup_fx = '{|term| {"Moss": [{artistName: "Moss", foreignArtistId: "m1"}, {artistName: "MOSS", foreignArtistId: "m1"}]} | get -o $term | default [] }'
let res = (call $"resolve-release 'Moss' 'Cries' ($none_fx) ($dup_fx)")
assert equal $res.method "artist"
assert equal $res.notes []

print "an ambiguous part of a split credit is declined while the other part resolves"
let artist_fx = '{|term| {"Moss": [{artistName: "Moss", foreignArtistId: "m1"}, {artistName: "Moss", foreignArtistId: "m2"}], "Lila": [{artistName: "Lila", foreignArtistId: "l"}]} | get -o $term | default [] }'
let res = (call $"resolve-release 'Moss & Lila' 'X' ($none_fx) ($artist_fx)")
assert equal $res.method "split"
assert equal (names $res) ["Lila"]
assert equal $res.notes ["ambiguous: 2 MusicBrainz artists named Moss"]

let two_album_fx = '{|term| {"Moss Cries": [{title: "Cries", foreignAlbumId: "a1", artist: {artistName: "Moss", foreignArtistId: "m1"}}, {title: "Cries", foreignAlbumId: "a2", artist: {artistName: "Moss", foreignArtistId: "m2"}}]} | get -o $term | default [] }'

print "album hits from different artists are declined with a note, then the artist rung runs"
let res = (call $"resolve-release 'Moss' 'Cries' ($two_album_fx) ($none_fx)")
assert equal $res.method "none"
assert equal $res.notes ["ambiguous: 2 MusicBrainz artists named Moss"]

print "of album hits from different artists, the one whose artist is in the catalog is picked"
let res = (call $"resolve-release 'Moss' 'Cries' ($two_album_fx) ($none_fx) ['m2']")
assert equal $res.method "album"
assert equal $res.album.foreignAlbumId "a2"
assert equal ($res.artists | get foreignArtistId) ["m2"]

print "several album hits by one artist are not ambiguous and the first wins"
let same_fx = '{|term| {"Moss Cries": [{title: "Cries", foreignAlbumId: "a1", artist: {artistName: "Moss", foreignArtistId: "m1"}}, {title: "Cries", foreignAlbumId: "a3", artist: {artistName: "Moss", foreignArtistId: "m1"}}]} | get -o $term | default [] }'
let res = (call $"resolve-release 'Moss' 'Cries' ($same_fx) ($none_fx)")
assert equal $res.method "album"
assert equal $res.album.foreignAlbumId "a1"
assert equal $res.notes []

let dummy_fx = '{|term| {"Dummy": [{artistName: "Dummy", foreignArtistId: "d1"}, {artistName: "Dummy", foreignArtistId: "d2"}]} | get -o $term | default [] }'
let mb_fx = '{|credit, album| [{title: "do you love the color of the sky?", foreignAlbumId: "rg", artist: {artistName: "Dummy", foreignArtistId: "d2"}}] }'

print "an album Lidarr's search misses is found through the MusicBrainz lookup, which also settles a shared artist name"
let res = (call $"resolve-release 'Dummy' 'do you love the color of the sky?' ($none_fx) ($dummy_fx) --mb-album-lookup ($mb_fx)")
assert equal $res.method "album"
assert equal $res.album.foreignAlbumId "rg"
assert equal ($res.artists | get foreignArtistId) ["d2"]
assert equal $res.notes ["album found by MusicBrainz search; Lidarr's search missed it"]

print "the MusicBrainz lookup is not consulted when Lidarr's search finds the album"
let album_fx = '{|term| [{title: "Cries", foreignAlbumId: "a1", artist: {artistName: "Moss", foreignArtistId: "m1"}}] }'
let res = (call $"resolve-release 'Moss' 'Cries' ($album_fx) ($none_fx) --mb-album-lookup {|c, a| error make {msg: 'called'} }")
assert equal $res.method "album"
assert equal $res.notes []

print "MusicBrainz lookup results pass the same exact title and credit match"
let res = (call $"resolve-release 'Dummy' 'something else' ($none_fx) ($dummy_fx) --mb-album-lookup ($mb_fx)")
assert equal $res.method "none"
assert equal $res.notes ["ambiguous: 2 MusicBrainz artists named Dummy"]

print "a failed MusicBrainz lookup leaves a note and the artist rungs still run"
let artist_fx = '{|term| {"Howie Lee": [{artistName: "Howie Lee", foreignArtistId: "hl"}]} | get -o $term | default [] }'
let res = (call $"resolve-release 'Howie Lee' 'Sun' ($none_fx) ($artist_fx) --mb-album-lookup {|c, a| error make {msg: 'busy'} }")
assert equal $res.method "artist"
assert equal (names $res) ["Howie Lee"]
assert equal $res.notes ["MusicBrainz search failed: busy"]

print "album-searches runs both searches by default, and an override turns the MusicBrainz one off"
let lookups = "{album: {|t| 'lidarr'}, mb_album: {|c, a| 'mb'}}"
assert equal (call $"let o = null; let s = \(album-searches ($lookups) $o\); {album: \(do $s.album 'x'\), mb: \(do $s.mb 'c' 'a'\)}") {album: "lidarr", mb: "mb"}
assert equal (call $"let s = \(album-searches ($lookups) {|t| 'override'}\); {album: \(do $s.album 'x'\), mb: $s.mb}") {album: "override", mb: null}

print "mb-release-group-query reduces both terms to letters, digits and spaces"
assert equal (call `mb-release-group-query "Guns N' Roses" 'Use Your "Illusion" (I)'`) `releasegroup:"use your illusion i" AND artist:(guns n roses)`
assert equal (call 'mb-release-group-query "Howie Lee" "???"') null

print "mb-release-group-ids keeps exact titles credited to an artist named in the credit"
let search = '{|q| {"release-groups": [
  {id: "keep", title: "Desolation Row", "artist-credit": [{name: "David Maranha", artist: {name: "David Maranha"}}, {name: "Rodrigo Amado", artist: {name: "Rodrigo Amado"}}]},
  {id: "credited-as", title: "Desolation Row", "artist-credit": [{name: "R. Amado", artist: {name: "Rodrigo Amado"}}]},
  {id: "other-title", title: "Desolation Row (Live)", "artist-credit": [{name: "David Maranha", artist: {name: "David Maranha"}}]},
  {id: "other-artist", title: "Desolation Row", "artist-credit": [{name: "Bob Dylan", artist: {name: "Bob Dylan"}}]},
  {id: "keep", title: "Desolation Row", "artist-credit": [{name: "David Maranha", artist: {name: "David Maranha"}}]}
]} }'
assert equal (call $"mb-release-group-ids 'David Maranha - Rodrigo Amado' 'Desolation Row' ($search)") ["keep" "credited-as"]
assert equal (call $"mb-release-group-ids 'Howie Lee' 'Sun' {|q| {error: 'x'} }") []
assert equal (call $"mb-release-group-ids 'Howie Lee' '???' {|q| error make {msg: 'called'} }") []

print "with-retries asks again through transient statuses and returns the first success"
let state = (mktemp)
"0" | save -f $state
let flaky = $"{|| let n = \(open '($state)' | into int\); \($n + 1\) | save -f '($state)'; if $n < 2 { {status: \(if $n == 0 { 503 } else { 429 }\), body: ''} } else { {status: 200, body: [ok]} } }"
assert equal (call $"with-retries 'GET x' ($flaky) --sleep {|d| }") ["ok"]
assert equal (open $state | into int) 3
rm $state

print "with-retries throws a non-transient status at once and gives up after the last delay"
let res = (^nu -c $"source '($script)'; with-retries 'GET x' {|| {status: 404, body: {message: 'gone'}} } --sleep {|d| error make {msg: 'slept'} }" | complete)
assert ($res.stderr | str contains "GET x failed: HTTP 404 (gone)")
let res = (^nu -c $"source '($script)'; with-retries 'GET x' {|| {status: 503, body: {error: 'busy'}} } --delays [1ms 1ms] --sleep {|d| }" | complete)
assert ($res.stderr | str contains "GET x failed: HTTP 503 after 3 attempts (busy)")

let path_ctx = "{root: '/music', music_root: '/data/music', watch_dir: '/data/import/bandcamp', staging_path: '/downloads/bandcamp'}"

print "to-container and to-host swap the watch dir and music root prefixes"
assert equal (call $"to-container ($path_ctx) '/data/import/bandcamp/.work/x/a.flac'") "/downloads/bandcamp/.work/x/a.flac"
assert equal (call $"to-container ($path_ctx) '/data/music/Artist/Album'") "/music/Artist/Album"
assert equal (call $"to-host ($path_ctx) '/music/Artist/Album'") "/data/music/Artist/Album"
assert equal (call $"to-host ($path_ctx) '/downloads/bandcamp'") "/data/import/bandcamp"

print "path translation matches whole components and errors outside both roots"
assert (fails $"to-container ($path_ctx) '/data/musicbox/x'")
assert (fails "to-container {root: '/music', music_root: '/data/music', watch_dir: '', staging_path: ''} '/tmp/x'")

print "decide-library-album accepts an album present in the library"
let res = (call "decide-library-album {albumType: 'Album', secondaryTypes: []} {id: 7} 'Studio Albums'")
assert equal $res.ok true

print "decide-library-album names the type and profile when the metadata profile hid the album"
let res = (call "decide-library-album {albumType: 'EP', secondaryTypes: []} null 'Studio Albums + EPs'")
assert equal $res.ok false
assert ($res.reason | str contains "EP")
assert ($res.reason | str contains "Studio Albums + EPs")

print "decide-library-album includes secondary types and omits an unknown profile"
let res = (call "decide-library-album {albumType: 'Album', secondaryTypes: ['Live', 'Compilation']} null ''")
assert equal $res.reason "Album/Live/Compilation release hidden by metadata profile"

print "partition-import-items takes only tracked items on the target album"
let items = '[{path: "a", album: {id: 5}, tracks: [{id: 1}]}, {path: "b", album: {id: 5}, tracks: []}, {path: "c", album: {id: 9}, tracks: [{id: 2}]}, {path: "d", album: null, tracks: []}]'
let res = (call $"partition-import-items ($items) 5")
assert equal ($res.take | get path) ["a"]
assert equal ($res.leave | get path) ["b" "c" "d"]

print "lidarr-wait keeps polling through a failed poll"
let state = (mktemp)
"0" | save -f $state
let poll = $"{|id| let n = \(open '($state)' | into int\); \($n + 1\) | save -f '($state)'; if $n == 0 { error make {msg: 'boom'} } else { {status: 'completed', result: 'successful'} } }"
let res = (call $"lidarr-wait {} 7 1min --poll ($poll)")
assert equal $res {status: "completed", result: "successful"}
rm $state

print "lidarr-wait reports a timeout instead of throwing when every poll fails"
let res = (call "lidarr-wait {} 7 1ms --poll {|id| error make {msg: 'boom'} }")
assert equal $res.status "timeout"

let staged_dir = (mktemp -d)
let ictx = $"{url: '', key: '', root: '/music', music_root: '/data/music', watch_dir: '($staged_dir)', staging_path: '/dl'}"
let two_items = $"{|path, t| [{id: 1, path: '/dl/a.flac', album: {id: 5}, tracks: [{id: 1}], quality: {q: 1}, rejections: []}, {id: 2, path: '/dl/b.flac', album: {id: 5}, tracks: [{id: 2}], quality: {q: 1}, rejections: []}] }"
let echo_then = '{|path, body, t| if $path == "/manualimport" { $body | each {|b| {id: $b.id, path: $b.path, album: {id: $b.albumId}, tracks: [{id: $b.id}], quality: $b.quality, rejections: []} } } else { CMD } }'

print "lidarr-import-release reports unsettled when the command POST errors, and still counts moved files"
touch $"($staged_dir)/a.flac" $"($staged_dir)/b.flac"
rm $"($staged_dir)/b.flac"
let post = ($echo_then | str replace CMD 'error make {msg: "boom"}')
let res = (call $"lidarr-import-release ($ictx) '($staged_dir)' 3 5 --api {get: ($two_items), post: ($post), wait: {|id, t| {status: 'timeout', result: ''} }}")
assert equal $res.settled false
assert equal $res.imported 1
assert equal $res.error true
assert ($res.reasons | any {|r| $r | str contains "boom" })

print "lidarr-import-release leaves a path outside the staging folder unimported and settles"
touch $"($staged_dir)/a.flac"
let stray_items = $"{|path, t| [{id: 1, path: '/dl/a.flac', album: {id: 5}, tracks: [{id: 1}], quality: {q: 1}, rejections: []}, {id: 2, path: '/elsewhere/b.flac', album: {id: 5}, tracks: [{id: 2}], quality: {q: 1}, rejections: []}] }"
let post = ($echo_then | str replace CMD '{id: 7}')
let wait = $"{|id, t| rm '($staged_dir)/a.flac'; {status: 'completed', result: 'successful'} }"
let res = (call $"lidarr-import-release ($ictx) '($staged_dir)' 3 5 --api {get: ($stray_items), post: ($post), wait: ($wait)}")
assert equal $res.settled true
assert equal $res.imported 1
assert equal $res.error false
assert ($res.reasons | any {|r| $r | str contains "outside the staging folder" })

print "lidarr-import-release settles with imported 0 when nothing is posted"
let post = ($echo_then | str replace CMD '{id: 7}')
let res = (call $"lidarr-import-release ($ictx) '($staged_dir)' 3 5 --api {get: {|path, t| [] }, post: ($post), wait: {|id, t| {status: 'completed', result: 'successful'} }}")
assert equal $res.settled true
assert equal $res.imported 0
assert equal $res.error false
assert ($res.reasons | any {|r| $r | str contains "/dl" })

print "lidarr-import-release reports an error when the identification call fails"
let res = (call $"lidarr-import-release ($ictx) '($staged_dir)' 3 5 --api {get: {|path, t| error make {msg: 'down'} }, post: ($post), wait: {|id, t| {status: 'completed', result: 'successful'} }}")
assert equal $res.settled true
assert equal $res.error true
assert ($res.reasons | any {|r| $r | str contains "down" })

print "lidarr-import-release reports an error when the command ends failed, but not when it merely imports nothing"
touch $"($staged_dir)/a.flac"
let one_item = $"{|path, t| [{id: 1, path: '/dl/a.flac', album: {id: 5}, tracks: [{id: 1}], quality: {q: 1}, rejections: []}] }"
let res = (call $"lidarr-import-release ($ictx) '($staged_dir)' 3 5 --api {get: ($one_item), post: ($post), wait: {|id, t| {status: 'failed', result: ''} }}")
assert equal $res.settled true
assert equal $res.error true
let res = (call $"lidarr-import-release ($ictx) '($staged_dir)' 3 5 --api {get: ($one_item), post: ($post), wait: {|id, t| {status: 'completed', result: 'unsuccessful'} }}")
assert equal $res.settled true
assert equal $res.error false

print "lidarr-import-release leaves albumReleaseId out of the update and forwards the one Lidarr chose to the command"
let capture = (mktemp -d)
let release_items = $"{|path, t| [{id: 1, path: '/dl/a.flac', album: {id: 5}, albumReleaseId: 0, tracks: [{id: 1}], quality: {q: 1}, rejections: []}] }"
let spy = $"{|path, body, t| if $path == '/manualimport' { $body | to json | save -f '($capture)/update.json'; $body | each {|b| {id: $b.id, path: $b.path, album: {id: $b.albumId}, albumReleaseId: 99, tracks: [{id: $b.id}], quality: $b.quality, rejections: []} } } else { $body | to json | save -f '($capture)/command.json'; {id: 7} } }"
let wait = $"{|id, t| rm '($staged_dir)/a.flac'; {status: 'completed', result: 'successful'} }"
let res = (call $"lidarr-import-release ($ictx) '($staged_dir)' 3 5 --api {get: ($release_items), post: ($spy), wait: ($wait)}")
assert equal $res.imported 1
let update = (open ($capture | path join update.json))
assert equal ($update | columns | sort) [albumId artistId id path quality replaceExistingFiles]
assert equal (open ($capture | path join command.json) | get files.0.albumReleaseId) 99
rm -r $capture
rm -r $staged_dir

print "album-folder appends the year only when there is one"
assert equal (call "album-folder 'Bankers' '2021'") "Bankers (2021)"
assert equal (call "album-folder 'Bankers' ''") "Bankers"

print "join-reasons drops blanks and duplicates"
assert equal (call "join-reasons ['a' '' 'b' 'a']") "a; b"
assert equal (call "join-reasons ['' '']") ""

print "import-outcome is lidarr-imported only when nothing was left in staging"
let res = (call "import-outcome 3 false false []")
assert equal $res {status: "lidarr-imported", reason: ""}
let res = (call "import-outcome 3 true false ['bad quality']")
assert equal $res.status "artist-only"
assert ($res.reason | str contains "3 file")
assert ($res.reason | str contains "bad quality")
assert equal (call "import-outcome 0 true false []") {status: "artist-only", reason: ""}

print "import-outcome reports a failed Lidarr call as error whatever was left in staging"
assert equal (call "import-outcome 0 true true ['down']") {status: "error", reason: "down"}
assert equal (call "import-outcome 2 false true ['down']") {status: "error", reason: "down"}

let place_dir = (mktemp -d)
let staged = ($place_dir | path join staged)
mkdir $staged
touch ($staged | path join a.flac) ($staged | path join cover.jpg)

print "has-audio sees audio files by extension and tolerates a missing dir"
assert equal (call $"has-audio '($staged)'") true
assert equal (call $"has-audio '($place_dir)/missing'") false
mkdir ($place_dir | path join art)
touch ($place_dir | path join art cover.jpg)
assert equal (call $"has-audio '($place_dir)/art'") false

let extras_ctx = $"{url: '', key: '', root: '/music', music_root: '($place_dir)/lib', watch_dir: '($place_dir)', staging_path: '/dl'}"
let album_dir = ($place_dir | path join lib Artist Album)
mkdir $album_dir
let extras = ($place_dir | path join extras)
mkdir ($extras | path join scans)
touch ($extras | path join cover.jpg) ($extras | path join scans back.jpg) ($extras | path join 01.flac)
"kept" | save ($album_dir | path join cover.jpg)

print "copy-extras copies what is left in staging into the imported album's folder without overwriting"
let get = "{|path, t| if $path == '/trackfile?albumId=5' { [{path: '/music/Artist/Album/01.flac'}] } else { error make {msg: 'unexpected'} } }"
assert equal (call $"copy-extras ($extras_ctx) 5 '($extras)' --get ($get)") ""
assert ($album_dir | path join scans back.jpg | path exists)
assert equal (open --raw ($album_dir | path join cover.jpg)) "kept"

print "copy-extras reports why it could not copy instead of throwing"
let res = (call $"copy-extras ($extras_ctx) 5 '($extras)' --get {|path, t| [] }")
assert ($res | str starts-with "extras not copied:")
let res = (call $"copy-extras ($extras_ctx) 5 '($extras)' --get {|path, t| error make {msg: 'down'} }")
assert equal $res "extras not copied: down"

print "copy-extras makes no API call when nothing is left in staging"
let empty_stage = ($place_dir | path join empty-stage)
mkdir $empty_stage
assert equal (call $"copy-extras ($extras_ctx) 5 '($empty_stage)' --get {|path, t| error make {msg: 'called'} }") ""
assert equal (call $"copy-extras ($extras_ctx) 5 '($place_dir)/missing' --get {|path, t| error make {msg: 'called'} }") ""

let row = "{artist: 'Howie Lee', album: 'BANKERS', year: '2021'}"

print "register-and-place with Lidarr disabled files at the legacy target as skipped"
let music = ($place_dir | path join music-skipped)
let res = (call $"register-and-place null ($row) '($staged)' '($music)'")
assert equal $res {status: "skipped", reason: "", target: $"($music)/Howie Lee/BANKERS", placed: true, settled: true}
assert ($"($music)/Howie Lee/BANKERS/a.flac" | path exists)

print "register-and-place reports a failed preflight as the reason and still places the files"
let music = ($place_dir | path join music-error)
let res = (call $"register-and-place {error: 'Lidarr down'} ($row) '($staged)' '($music)'")
assert equal $res.status "error"
assert equal $res.reason "Lidarr down"
assert equal $res.placed true
assert ($"($music)/Howie Lee/BANKERS/a.flac" | path exists)

print "register-and-place contains a lookup failure and places at the legacy target"
let music = ($place_dir | path join music-throw)
let dead_ctx = $"{url: 'http://127.0.0.1:9', key: 'k', root: '/music', qid: 1, mid: 1, profile: 'P', music_root: '($music)', watch_dir: '($place_dir)', staging_path: '/dl'}"
let res = (call $"register-and-place ($dead_ctx) ($row) '($staged)' '($music)'")
assert equal $res.status "error"
assert ($res.reason | str starts-with "Lidarr error:")
assert equal $res.placed true
assert equal $res.settled true
assert ($"($music)/Howie Lee/BANKERS/a.flac" | path exists)

print "register-and-place reports placed false when the placement itself fails"
let blocker = ($place_dir | path join blocker)
touch $blocker
let res = (call $"register-and-place null ($row) '($staged)' '($blocker)'")
assert equal $res.status "error"
assert equal $res.placed false
assert ($res.reason | str contains "placing files")
print "staging-dir never hands out a directory an earlier release left behind"
let first = (call $"staging-dir '($place_dir)'")
touch ($first | path join stale.flac)
let second = (call $"staging-dir '($place_dir)'")
assert ($first != $second)
assert equal (ls $second | length) 0
assert ($"($first)/stale.flac" | path exists)
rm -r $place_dir

print "all tests passed"
