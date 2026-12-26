#!/usr/bin/env nu

# List every independent failure in the log of a
# `nix build --keep-going --print-build-logs` run, as JSON or as markdown:
#
#     nu .github/scripts/build-failures.nu build.log
#     nu .github/scripts/build-failures.nu build.log --markdown
#
# Nix words each kind of failure differently (a failed builder, a hash
# mismatch, a missing output, an evaluation error), so this takes every
# top-level `error:` block and drops the ones that only report a failed
# dependency. --print-build-logs prefixes builder output with the package
# name, so an `error:` in column 0 is always nix's own.

const max_lines = 60
const max_line_length = 300

# A compiler command line can run to thousands of characters, and the messages
# have to fit in a PR body.
def shorten []: list<string> -> string {
    last $max_lines
    | each {|line|
        if ($line | str length) > $max_line_length {
            $"($line | str substring 0..<$max_line_length)…"
        } else { $line }
    }
    | str join "\n"
}

def parse-block []: list<string> -> record {
    let block = $in
    let paths = ($block | first | parse --regex `'(?<path>/nix/store/[a-z0-9]{32}-(?<name>[^']+?)(?:\.drv)?)'`)

    if ($paths | is-not-empty) {
        { name: $paths.0.name, key: $paths.0.path, message: ($block | shorten) }
    } else {
        # An evaluation error opens with its trace; the last `error:` says what
        # went wrong.
        let reason = ($block | parse --regex `^\s*error: (?<text>.+)$` | get text | prepend "nix error" | last)
        { name: $reason, key: $reason, message: ($block | shorten) }
    }
}

export def extract-failures [log: path]: nothing -> list<any> {
    # The log can reach hundreds of megabytes, so sed cuts it down to the error
    # blocks: an `error:` line and the indented or blank lines under it.
    let lines = (^sed -n -e '/^error:/!d' -e ':a' -e 'p;n' -e '/^[[:space:]]/ba' -e '/^$/ba' -e '/^error:/ba' $log | lines)

    let starts = ($lines | enumerate | where {|l| $l.item starts-with "error:" } | get index)
    let ends = ($starts | skip 1 | append ($lines | length))

    let failures = ($starts
        | zip $ends
        | each {|span| $lines | slice $span.0..<$span.1 }
        | where {|block| not (($block | get 1? | default "") =~ `^\s+Reason: \d+ dependenc(y|ies) failed`) }
        | each { parse-block }
        # A failure on a remote builder is reported twice, and only the first
        # report carries the log.
        | uniq-by key)

    if ($failures | is-not-empty) { return $failures }

    # Keyed by content, so that two hosts cut off at different points stay apart.
    let tail = (^tail -n 20 $log | lines | shorten)
    [{ name: "end of build log", key: $tail, message: $tail }]
}

# A four-backtick fence, because a build log line containing a triple backtick
# would close a shorter one early.
export def render-failure [failure: record, note: string = ""]: nothing -> string {
    let name = ($failure.name | str replace --all "<" "&lt;")
    $"<details><summary><b>($name)</b>($note)</summary>\n\n````\n($failure.message)\n````\n\n</details>"
}

def main [log: path, --markdown] {
    let failures = (extract-failures $log)
    if $markdown {
        $failures | each {|f| render-failure $f } | prepend "## Build Failures" | str join "\n\n"
    } else {
        $failures | to json
    }
}
