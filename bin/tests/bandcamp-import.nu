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

print "credit-groupings lists longest runs first, then left to right, without the whole credit"
assert equal (call 'credit-groupings "A & B, C"') ["A & B" "B, C" "A" "B" "C"]

print "credit-groupings never splits inside a word"
assert equal (call 'credit-groupings "Xiu Xiu"') []
assert equal (call 'credit-groupings "Andrew Bird"') []

print "credit-groupings treats separators case-insensitively and x only as a standalone word"
assert equal (call 'credit-groupings "A X B"') ["A" "B"]
assert equal (call 'credit-groupings "A FEAT. B"') ["A" "B"]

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
assert ($res.reasons | any {|r| $r | str contains "boom" })

print "lidarr-import-release leaves a path outside the staging folder unimported and settles"
touch $"($staged_dir)/a.flac"
let stray_items = $"{|path, t| [{id: 1, path: '/dl/a.flac', album: {id: 5}, tracks: [{id: 1}], quality: {q: 1}, rejections: []}, {id: 2, path: '/elsewhere/b.flac', album: {id: 5}, tracks: [{id: 2}], quality: {q: 1}, rejections: []}] }"
let post = ($echo_then | str replace CMD '{id: 7}')
let wait = $"{|id, t| rm '($staged_dir)/a.flac'; {status: 'completed', result: 'successful'} }"
let res = (call $"lidarr-import-release ($ictx) '($staged_dir)' 3 5 --api {get: ($stray_items), post: ($post), wait: ($wait)}")
assert equal $res.settled true
assert equal $res.imported 1
assert ($res.reasons | any {|r| $r | str contains "outside the staging folder" })

print "lidarr-import-release settles with imported 0 when nothing is posted"
let post = ($echo_then | str replace CMD '{id: 7}')
let res = (call $"lidarr-import-release ($ictx) '($staged_dir)' 3 5 --api {get: {|path, t| [] }, post: ($post), wait: {|id, t| {status: 'completed', result: 'successful'} }}")
assert equal $res.settled true
assert equal $res.imported 0
rm -r $staged_dir

print "all tests passed"
