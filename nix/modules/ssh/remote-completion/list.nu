# Lists one directory for a client's remote path completion. sshd runs this as
# the forced command of a restricted key, so the client cannot choose what
# runs here: its request arrives on stdin as JSON data, `{dir, prefix}`, and
# never passes through a shell. The reply is a JSON list of `{name, dir}`
# entries of `dir` whose names start with `prefix`.
#
# Any malformed request gets an empty list rather than an error, so the
# client's completion menu simply stays empty.

# The longest request read; anything longer fails to parse and lists nothing.
const MAX_REQUEST_BYTES = 4096

def is-clean [text: any]: nothing -> bool {
  ($text | describe) == "string" and $text !~ '[\x00-\x1f\x7f]'
}

def main [--limit: int = 500] {
  let request = try { ^$HEAD -c $MAX_REQUEST_BYTES | from json } catch { null }
  if not (($request | describe) starts-with "record") {
    return ([] | to json -r)
  }

  let dir = $request.dir?
  let prefix = $request.prefix?
  if not ((is-clean $dir) and (is-clean $prefix)) or ($prefix | str contains "/") {
    return ([] | to json -r)
  }

  # Relative paths, like scp's, are relative to the home directory sshd
  # starts this in.
  let target = if $dir == "" { "." } else { $dir | path expand }
  if ($target | path type) != "dir" {
    return ([] | to json -r)
  }

  let show_hidden = $prefix | str starts-with "."
  # A string variable is never glob-expanded, so a `*` or `[` in the
  # requested path is matched literally.
  let entries = try { ls --all --short-names $target | collect } catch { [] }

  $entries
  | where {|e|
    ($e.name | str starts-with $prefix) and ($show_hidden or not ($e.name | str starts-with ".")) and (is-clean $e.name)
  }
  | sort-by name
  | first $limit
  | each {|e|
    let is_dir = $e.type == "dir" or ($e.type == "symlink" and (($target | path join $e.name | path expand | path type) == "dir"))
    {name: $e.name, dir: $is_dir}
  }
  | to json -r
}
