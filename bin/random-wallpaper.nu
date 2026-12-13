#!/usr/bin/env nu

const log_file_path = "~/.local/share/random-wallpaper/log.json"

const image_extensions = [jpg jpeg png webp]

# Enumerate connected outputs for the given desktop. Returns a list of strings:
# - wayland:  output names (e.g. "DP-1", "DP-3") via `awww query --json`
# - noctalia: the same connector names, via niri
# - xserver:  monitor names via `xrandr --listactivemonitors`
# - darwin:   desktop indices ("1", "2", ...) — macOS addresses displays by index
def get_outputs [desktop: string]: nothing -> list<string> {
    match $desktop {
        "wayland" => {
            # `awww query --json` emits an object keyed by daemon namespace,
            # each holding one record per output:
            #   {"": [{"name": "DP-1", "width": 3840, ...}]}
            # The default namespace is the empty string; collect across every
            # key so a custom `awww-daemon --namespace` still resolves. awww
            # prints nothing at all when it knows of no outputs, which
            # `from json` would reject — hence the guard.
            let raw = (^awww query --json | str trim)

            if ($raw | is-empty) {
                []
            } else {
                $raw | from json | values | flatten | get name
            }
        },
        "noctalia" => {
            # noctalia has no IPC verb that lists outputs, and wallpaper-set
            # rejects any connector the compositor is not currently driving,
            # so ask niri. Outputs disabled in niri's config are still listed
            # there, just without a logical geometry.
            ^niri msg --json outputs
                | from json
                | values
                | where {|o| $o.logical? != null }
                | get name
        },
        "xserver" => {
            ^xrandr --listactivemonitors
                | lines
                | skip 1
                | each {|l| $l | split row " " | last | str trim }
                | where {|n| ($n | str length) > 0 }
        },
        "darwin" => {
            let count = (
                ^osascript -e 'tell application "System Events" to count desktops'
                | str trim
                | into int
            )
            1..$count | each {|i| $i | into string }
        },
        _ => []
    }
}

# Apply a single wallpaper to all displays for the given desktop. Used both
# for the non-perDisplay case and as the fallback when output enumeration
# fails under --per-display.
def set_single [desktop: string, filename: string] {
    match $desktop {
        "wayland" => { ^awww img $filename },
        # Without a connector noctalia updates every output plus its default
        # entry in one batch.
        "noctalia" => { ^noctalia msg wallpaper-set $filename },
        "xserver" => { ^feh --bg-fill $filename },
        "darwin" => {
            let script = $'tell application "System Events" to tell every desktop to set picture to POSIX file "($filename)"'
            ^osascript -e $script
        }
    }
}

# Apply a wallpaper to one display only. `output` is whatever get_outputs
# returned for the desktop.
def set_output [desktop: string, output: string, filename: string] {
    match $desktop {
        "wayland" => { ^awww img --outputs $output $filename },
        "noctalia" => { ^noctalia msg wallpaper-set $output $filename },
        "darwin" => {
            let script = $'tell application "System Events" to tell desktop ($output) to set picture to POSIX file "($filename)"'
            ^osascript -e $script
        },
        _ => {
            print -e $"Desktop '($desktop)' cannot address a single display."
            exit 1
        }
    }
}

# noctalia's unit is Type=simple, so at login this can run before its socket
# answers. wallpaper-get is a cheap, side-effect-free probe.
def wait_for_noctalia [] {
    for _attempt in 1..30 {
        let probe = (do { ^noctalia msg wallpaper-get } | complete)
        if $probe.exit_code == 0 { return }
        sleep 1sec
    }
    print -e "noctalia did not answer over IPC within 30s."
    exit 1
}

# The Unsplash photo id behind a pool file, or null for an image from
# elsewhere. `seed` saves "<id>.jpg"; the site's Download button saves
# "<photographer>-<id>-unsplash.jpg". Ids are 11 characters and may themselves
# contain "-", hence the fixed-width match.
def photo_id [file: string]: nothing -> any {
    let stem = ($file | path parse | get stem)
    let from_site = ($stem | parse -r '^(?:.*-)?(?<id>[\w-]{11})-unsplash$')

    if ($from_site | is-not-empty) {
        $from_site.0.id
    } else if ($stem =~ '^[\w-]{11}$') {
        $stem
    } else {
        null
    }
}

# Choose up to `count` distinct images from the pool, avoiding anything shown
# in the last half-pool's worth of rotations so a small pool still cycles
# through everything before repeating. Returns fewer than `count` only when
# the pool itself is smaller.
def pick_wallpapers [pool_dir: string, count: int, log_file: string]: nothing -> list<string> {
    # The pool may be a Syncthing folder, whose conflict copies
    # ("<name>.sync-conflict-<date>-<time>-<device>.jpg") keep the image
    # extension but duplicate an image already in the pool.
    let pool = (
        ls $pool_dir
            | where type == file
            | where {|f| ($f.name | path parse | get extension | str lowercase) in $image_extensions }
            | where {|f| not ($f.name | path basename | str contains ".sync-conflict-") }
            | get name
    )

    if ($pool | is-empty) {
        print -e $"No images in ($pool_dir). Download some from unsplash.com into it, or run `random-wallpaper seed`."
        exit 1
    }

    # Older log records predate the pool and carry only an id; their files
    # were named "<id>.jpg", so matching on either key covers both.
    let recent = (
        open $log_file
            | last (($pool | length) // 2)
            | each {|r| [$r.id? $r.file?] }
            | flatten
            | compact
    )
    let fresh = ($pool | where {|f| (photo_id $f) not-in $recent and ($f | path basename) not-in $recent })
    let candidates = if ($fresh | length) >= $count { $fresh } else { $pool }

    $candidates | shuffle | first $count
}

def record_shown [log_file: string, files: list<string>] {
    let shown_at = (date now | format date "%+")
    let records = (
        $files | each {|f|
            let id = (photo_id $f)
            {
                id: $id
                file: ($f | path basename)
                html_link: (if $id == null { null } else { $"https://unsplash.com/photos/($id)" })
                shown_at: $shown_at
            }
        }
    )

    open $log_file
        | append $records
        | to json
        | save -f $log_file
}

def main [
    --desktop: string,
    --pool-dir: string,   # directory of images to rotate through
    --per-display,        # set a distinct wallpaper on each connected display
    --output: string,     # set a wallpaper on this one display only
] {
    if $pool_dir == null {
        print -e "--pool-dir is required."
        exit 1
    }

    let log_file = ($log_file_path | path expand)

    if not ($log_file | path exists) {
        mkdir ($log_file | path dirname)
        "[]" | save -f $log_file
    }

    let pool = ($pool_dir | path expand)
    mkdir $pool

    if $desktop == "noctalia" {
        wait_for_noctalia
    }

    if $output != null {
        let files = (pick_wallpapers $pool 1 $log_file)
        set_output $desktop $output $files.0
        record_shown $log_file $files
    } else if not $per_display {
        let files = (pick_wallpapers $pool 1 $log_file)
        set_single $desktop $files.0
        record_shown $log_file $files
    } else {
        let outputs = (get_outputs $desktop)

        if ($outputs | is-empty) {
            print -e $"Could not enumerate outputs for desktop '($desktop)'; falling back to single wallpaper."
            let files = (pick_wallpapers $pool 1 $log_file)
            set_single $desktop $files.0
            record_shown $log_file $files
        } else {
            let picked = (pick_wallpapers $pool ($outputs | length) $log_file)
            # Only a pool smaller than the display count runs out; reuse
            # images rather than leave a display unchanged.
            let files = ($outputs | enumerate | each {|o| $picked | get ($o.index mod ($picked | length)) })

            if $desktop == "xserver" {
                # feh assigns positional images to monitors in order.
                ^feh --bg-fill ...$files
            } else {
                for pair in ($outputs | zip $files) {
                    set_output $desktop $pair.0 $pair.1
                }
            }

            record_shown $log_file $files
        }
    }
}

# GET against the Unsplash API. Returns null once the hourly quota is spent,
# so a seed can stop cleanly and resume on a later run.
def unsplash_get [url: string, headers: list<string>]: nothing -> any {
    let res = (http get --full --allow-errors --headers $headers $url)

    if $res.status == 403 and (($res.body | to text) =~ "Rate Limit") {
        return null
    }

    if $res.status != 200 {
        error make {msg: $"Unsplash returned HTTP ($res.status) for ($url)"}
    }

    $res.body
}

# Download the photos an Unsplash user has liked into the pool, newest first.
# Run by hand: Unsplash's API guidelines rule out automated wallpaper apps, so
# the rotation itself never touches the API. Photos already in the pool are
# skipped, so re-running resumes a seed cut short by the hourly quota and
# picks up new likes.
def "main seed" [
    username: string,       # Unsplash handle whose likes to download
    --pool-dir: string,     # directory to download into
    --token-file: string,   # file holding the Unsplash access key
    --limit: int,           # only the N most recent likes
    --include-portrait,     # also keep photos taller than they are wide
] {
    if $pool_dir == null or $token_file == null {
        print -e "--pool-dir and --token-file are required."
        exit 1
    }

    let headers = [Authorization $"Client-ID (open $token_file | str trim)" Accept-Version v1]
    let pool = ($pool_dir | path expand)
    mkdir $pool

    let wanted = if $limit == null { 1_000_000 } else { $limit }
    let likes = (
        generate {|page|
            let batch = (unsplash_get $"https://api.unsplash.com/users/($username)/likes?per_page=30&page=($page)" $headers)
            if $batch == null {
                print -e "Unsplash's hourly quota ran out while listing likes; the list is partial."
                {}
            } else if ($batch | length) < 30 or ($page * 30) >= $wanted {
                {out: $batch}
            } else {
                {out: $batch, next: ($page + 1)}
            }
        } 1
            | flatten
            | first $wanted
    )

    let kept = if $include_portrait { $likes } else { $likes | where {|p| $p.width >= $p.height } }
    let present = (ls $pool | get name | each {|f| photo_id $f } | compact)
    let todo = ($kept | where id not-in $present)

    print -e $"($likes | length) likes: ($likes | length | $in - ($kept | length)) portrait skipped, ($kept | length | $in - ($todo | length)) already in the pool, ($todo | length) to download."

    for photo in ($todo | enumerate) {
        # The API guidelines require hitting download_location for every
        # download. It counts against the hourly quota; the image fetch from
        # images.unsplash.com does not.
        if (unsplash_get $photo.item.links.download_location $headers) == null {
            print -e $"Unsplash's hourly quota is spent after ($photo.index) downloads. Run the same command again in an hour to continue."
            return
        }

        http get $photo.item.urls.full | save -f $"($pool)/($photo.item.id).jpg"
        print -e $"[($photo.index + 1)/($todo | length)] ($photo.item.id) by ($photo.item.user.name)"
    }
}
