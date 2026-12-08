export use ./colored_man_pages.nu
export use ./net.nu
export use ./nix.nu
export use ./util.nu

# Runs ^tokei and returns the output as a Nu record.
export def tokei-summary [] {
  let output = (^tokei --output json | from json)
  let total = ($output | get Total.code)

  let langs = ($output | columns | drop)

  let lang_stats = ($langs | each { |lang_name|
    let lang = ($output | get $lang_name)

    let code = ($lang | get code)
    let comments = ($lang | get comments)
    let blanks = ($lang | get blanks)
    let lines = $code + $comments + $blanks

    {
        language: $lang_name,
        files: ($lang | get reports | length),
        lines: $lines,
        code: $code,
        comments: $comments,
        blanks: $blanks,
        percentage: ($code / $total),
    }
  } );

  $lang_stats
}

# Export English dictionary from ^aspell
export def words [] {
  if (which aspell | length) < 1 {
     error make {msg: "Aspell is not present in the PATH." help: "Install Aspell and/or add it to the PATH."}
  }

  ^aspell -d en dump master
  | ^aspell -l en expand
  | lines
}

# Returns a random element from a list.
export def "get random" []: list<any> -> any {
  let count = ($in | length)

  let idx = (..($count - 1) | collect | shuffle | first)

  $in | get $idx
}

# Rotates chars in string by n.
export def rotn [n: int]: string -> string {
  let min = 'a' | into binary | into int
  let max = ('z' | into binary | into int) + 1

  $in | str lowercase | split chars | each {
    into binary
    | into int
    | do {
        let c = ($in + $n)
            if $c > $max {
                $min + $c mod $max
            } else {
                $c
            }
        }
    | char -i $in
  }
    | str join
}

# Joins hard-wrapped lines into single lines, keeping blank-line paragraph
# breaks, like Emacs' unfill-region. Words split across lines with a hyphen
# are rejoined.
#
# With no pipeline input, unfills the clipboard in place.
export def unfill [
  --keep-hyphens (-k) # Keep a hyphen at the end of a line, joining "self-\naware" as "self-aware"
]: [
  string -> string
  nothing -> string
] {
  let input = $in
  let from_clipboard = $input == null
  let wayland = ($env.WAYLAND_DISPLAY? | is-not-empty)
  let macos = $nu.os-info.name == "macos"

  if $from_clipboard and not ($wayland or $macos) {
    error make {msg: "No input, and no clipboard to read from." help: "Pipe text into unfill."}
  }

  let text = if not $from_clipboard {
    $input
  } else if $wayland {
    ^wl-paste --no-newline
  } else {
    ^pbpaste
  }

  # PDF viewers and word processors break lines with more than \n: CR, the
  # Unicode line/paragraph separators, NEL, VT and FF all paste as newlines.
  let normalized = $text
    | str replace --all --regex '\r\n?|[\x{0B}\x{0C}\x{85}\x{2028}]' "\n"
    | str replace --all --regex '\x{2029}' "\n\n"

  let unfilled = $normalized
    | split row --regex '\n\s*\n'
    | each {|paragraph|
        let dehyphenated = if $keep_hyphens {
          $paragraph
        } else {
          # Only a hyphen between lowercase letters marks a word broken by
          # hyphenation; "COVID-\n19" and "pre-\nAI" keep theirs.
          $paragraph | str replace --all --regex '(\p{Ll})-\n\s*(\p{Ll})' '${1}${2}'
        }
        $dehyphenated
          | str replace --all --regex '(\S-)\n\s*' '${1}'
          | str replace --all --regex '\x{AD}(\n\s*)?' ''
          | str replace --all --regex '\s+' ' '
          | str trim
      }
    | where {|p| $p != "" }
    | str join "\n\n"

  if $from_clipboard {
    if $wayland {
      $unfilled | ^wl-copy --type text/plain
    } else {
      $unfilled | ^pbcopy
    }
  }

  $unfilled
}

# Converts a dotenv file into a Nushell record, with the env variable names as keys.
export def "read-dotenv" [
  file?: path # If a raw string is not passed into this command, you must specify a file to open and read
]: [
  string -> record
  nothing -> record
] {
    let input = if $in == null {
      open $file
    } else {
      $in
    }

    $input
        | lines
        | where { |line| ($line | str trim) != "" and (not ($line | str starts-with '#')) }
        | split column --number 2 '='
        | rename left right
        | reduce --fold {} { |row, acc| $acc | merge { $row.left: $row.right } }
}

# TODO find ports used in a set of yaml files
# export def "compose-ports" [
#   paths: glob
# ]: nothing -> list<int> {

# }
