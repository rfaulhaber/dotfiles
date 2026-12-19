# Completes from an opted-in host: the path in `host:path` arguments of scp,
# rsync and sftp, and the remote command of `ssh host '…'` (command names,
# systemd units, paths and flags). Every other completion goes to the external
# completer configured before this file is sourced (carapace).
#
# The remote end is a forced-command key that only lists directories, so
# everything remote is derived from listings: installed units rather than
# running ones, commands from the system's bin directories. The path travels
# as JSON on stdin, never through a remote shell, and nothing sent back is
# trusted: names are re-checked and quoted here before they reach the command
# line. REMOTE_COMPLETION is defined by the Nix module ahead of this file.

# Words that read back as themselves both as a bare nushell argument and to
# the remote nushell. Anything else could be a subexpression, variable or
# glob there, so it gets quoted.
const _RC_BARE = '^[A-Za-z0-9_@%+=:,./~-]+$'

# ssh options that take a value, per ssh(1).
const _RC_SSH_VALUE_FLAGS = "BbcDEeFIiJLlmOoPpRSWw"

const _RC_UNIT_SUFFIX = '\.(service|socket|timer|target|mount|automount|path|slice|scope|swap)$'

# systemctl verbs whose arguments are units.
const _RC_UNIT_VERBS = [
  status start stop restart reload try-restart reload-or-restart
  try-reload-or-restart kill clean freeze thaw cat show help reset-failed
  enable disable reenable preset is-active is-failed is-enabled mask unmask
  edit revert list-dependencies list-units list-unit-files
]

# Commands whose first argument is a subcommand carapace knows without asking
# the local system. Anything further along (a container, a dataset) would be
# answered from the local host, so it isn't completed.
const _RC_SUBCOMMANDS = [systemctl podman zfs zpool nix]

def _remote-completion-clean [text: any]: nothing -> bool {
  ($text | describe) == "string" and $text !~ '[\x00-\x1f\x7f]'
}

# Quote a value so the command line parses it back to the same string. A JSON
# string is also a valid nushell double-quoted string once control characters
# are ruled out, and nushell never interpolates one.
def _remote-completion-quote [text: string]: nothing -> string {
  if $text =~ $_RC_BARE { $text } else { $text | to json }
}

# The entries of `dir` on `host` whose names start with `prefix`.
def _remote-completion-fetch [host: record, dir: string, prefix: string]: nothing -> list<any> {
  let c = $REMOTE_COMPLETION
  # -F none keeps ~/.ssh/config out of it: no agent, no fallback to a login
  # key, and a control socket that no ordinary ssh session will pick up.
  let ssh_args = [
    -F none -T
    -o BatchMode=yes
    -o IdentitiesOnly=yes -o IdentityAgent=none -o $"IdentityFile=($c.keyFile)"
    -o StrictHostKeyChecking=yes -o UpdateHostKeys=no -o UserKnownHostsFile=/dev/null
    -o $"GlobalKnownHostsFile=($c.knownHosts)" -o $"HostKeyAlias=($host.hostKeyAlias)"
    -o $"HostKeyAlgorithms=($c.hostKeyAlgorithms)"
    -o $"ConnectTimeout=($c.timeout)" -o ServerAliveInterval=1 -o ServerAliveCountMax=2
    -o ControlMaster=auto -o $"ControlPath=($c.controlPath)" -o ControlPersist=60s
    -o LogLevel=QUIET
    -p ($host.port | into string) -l $c.user $host.hostName
    # Ignored by the forced command; an unrestricted login would fail on it
    # instead of reading the request as shell input.
    remote-path-list
  ]
  # ConnectTimeout bounds only the handshake. This also bounds a listing that
  # hangs, such as one on a suspended pool.
  let result = {dir: $dir, prefix: $prefix}
  | to json -r
  | run-external $c.timeoutBin ...["--kill-after=1" $"($c.timeout)s" $c.ssh ...$ssh_args]
  | complete
  if $result.exit_code != 0 { return [] }

  let entries = try { $result.stdout | from json } catch { [] }
  if not (($entries | describe) =~ '^(list|table)') { return [] }

  $entries
  | where {|e|
    (($e | describe) starts-with "record") and (_remote-completion-clean $e.name?) and (($e.dir? | describe) == "bool") and $e.name !~ '/' and $e.name not-in ["" "." ".."] and ($e.name | str starts-with $prefix)
  }
  | first $c.maxEntries
}

# Parse a `[user@]alias:path` token aimed at an opted-in host, or null.
def _remote-completion-target [text: string]: nothing -> any {
  let text = $text | str replace --regex '^[\x27"`]' '' | str replace --regex '[\x27"`]$' ''
  let match = $text | parse --regex '^(?:(?<user>[^@:/]+)@)?(?<alias>[^@:/]+):(?<path>.*)$'
  if ($match | is-empty) { return null }
  # An optional group that didn't match parses as nothing, not "".
  let m = $match | first | update user { default "" }

  let host = $REMOTE_COMPLETION.hosts | get --optional $m.alias
  # The completion key is authorized for one account only. A leading `:` is
  # rsync's `host::module` daemon syntax, which has no filesystem to list.
  if $host == null or ($m.user not-in ["" $REMOTE_COMPLETION.user]) or ($m.path | str starts-with ":") or not (_remote-completion-clean $m.path) {
    return null
  }

  {
    user: $m.user
    alias: $m.alias
    host: $host
    dir: ($m.path | str replace --regex '[^/]*$' '')
    prefix: ($m.path | str replace --regex '^.*/' '')
  }
}

def _remote-completion-paths [target: record]: nothing -> list<any> {
  let login = if $target.user == "" { "" } else { $"($target.user)@" }
  _remote-completion-fetch $target.host $target.dir $target.prefix
  | each {|e|
    let suffix = if $e.dir { "/" } else { "" }
    {
      value: (_remote-completion-quote $"($login)($target.alias):($target.dir)($e.name)($suffix)")
      display_override: $"($e.name)($suffix)"
      kind: (if $e.dir { "directory" } else { "file" })
      # A directory leaves the cursor after its slash, ready for the next Tab.
      append_whitespace: (not $e.dir)
    }
  }
}

# Find ssh's destination among its arguments: `{alias, host, index}` for an
# opted-in host reached as the completion user, or null.
def _remote-completion-ssh-destination [args: list<string>]: nothing -> any {
  mut login = ""
  mut options_done = false
  mut i = 0
  while $i < ($args | length) {
    let arg = $args | get $i
    if not $options_done and $arg == "--" {
      $options_done = true
    } else if $options_done or not ($arg starts-with "-") or $arg == "-" {
      let match = $arg | parse --regex '^(?:(?<user>[^@:/]+)@)?(?<alias>[^@:/]+)$'
      if ($match | is-empty) { return null }
      let m = $match | first | update user { default "" }
      let user = if $m.user != "" { $m.user } else { $login }
      let host = $REMOTE_COMPLETION.hosts | get --optional $m.alias
      if $host == null or $user not-in ["" $REMOTE_COMPLETION.user] { return null }
      return {alias: $m.alias, host: $host, index: $i}
    } else {
      # In a cluster like -tt or -p22 the first value-taking letter consumes
      # the rest of the cluster, or the next argument when nothing follows.
      let letters = $arg | str substring 1.. | split chars
      let flag = $letters | enumerate | where {|l| $_RC_SSH_VALUE_FLAGS | str contains $l.item } | get --optional 0
      if $flag != null {
        let attached = $letters | skip ($flag.index + 1) | str join
        let value = if $attached != "" { $attached } else { $args | get --optional ($i + 1) | default "" }
        if $flag.item == "l" { $login = $value }
        if $attached == "" { $i += 1 }
      }
    }
    $i += 1
  }
  null
}

# The words a privilege wrapper runs, with the wrapper and its options removed.
def _remote-completion-unwrap [words: list<string>]: nothing -> list<string> {
  if ($words | get --optional 0) not-in [sudo doas] { return $words }
  mut rest = $words | skip 1
  while ($rest | get --optional 0 | default "") starts-with "-" {
    let option = $rest | first
    $rest = $rest | skip (if $option in ["-u" "-g" "-C" "-D" "-h" "-p" "-r" "-t" "-U"] { 2 } else { 1 })
  }
  $rest
}

# Candidates for the word being typed in a remote command line: records of
# `{word, display, kind, space, description?}`, where `word` is the full remote
# word to insert.
def _remote-completion-ssh-candidates [host: record, words: list<string>, partial: string]: nothing -> list<any> {
  let c = $REMOTE_COMPLETION

  if $partial =~ '^(/|~|\.\.?/)' {
    let dir = $partial | str replace --regex '[^/]*$' ''
    return (
      _remote-completion-fetch $host $dir ($partial | str replace --regex '^.*/' '')
      | each {|e|
        let suffix = if $e.dir { "/" } else { "" }
        {word: $"($dir)($e.name)($suffix)", display: $"($e.name)($suffix)", kind: (if $e.dir { "directory" } else { "file" }), space: (not $e.dir)}
      }
    )
  }

  if ($words | is-empty) {
    # An empty prefix would fill the listing cap with the start of the
    # alphabet, so command names need at least one character.
    let caret = if ($partial starts-with "^") { "^" } else { "" }
    let prefix = $partial | str replace --regex '^\^' ''
    if $prefix == "" { return [] }
    let externals = $c.commandDirs | each {|dir| _remote-completion-fetch $host $dir $prefix } | flatten | where {|e| not $e.dir } | each {|e| $e.name }
    # The fleet runs the same nushell as this shell, so its built-ins match.
    let builtins = if $caret != "" { [] } else {
      help commands | where command_type in [built-in keyword] | get name | each { split row " " | first } | where {|n| $n starts-with $prefix }
    }
    return ($externals | append $builtins | uniq | sort | each {|n| {word: $"($caret)($n)", display: $n, kind: "command", space: true} })
  }

  let command = $words | first | str replace --regex '^\^' '' | path basename
  let rest = $words | skip 1
  let previous = $rest | last 1 | get --optional 0 | default ""
  let attached = $partial | parse --regex '^(?<flag>--(?:user-)?unit=)(?<unit>.*)$' | get --optional 0
  let verb = $rest | where {|w| not ($w starts-with "-") } | get --optional 0

  let wants_unit = match $command {
    "journalctl" => ($previous in ["-u" "--unit" "--user-unit"] or $attached != null)
    "systemctl" => ($verb in $_RC_UNIT_VERBS and not ($partial starts-with "-"))
    _ => false
  }
  if $wants_unit {
    let user_scope = "--user" in $rest or $previous == "--user-unit" or ($attached.flag? == "--user-unit=")
    let flag = $attached.flag? | default ""
    let prefix = $attached.unit? | default $partial
    return (
      if $user_scope { $c.userUnitDirs } else { $c.unitDirs }
      | each {|dir| _remote-completion-fetch $host $dir $prefix }
      | flatten
      | where {|e| not $e.dir and $e.name =~ $_RC_UNIT_SUFFIX }
      | each {|e| $e.name }
      | uniq
      | sort
      | each {|n| {word: $"($flag)($n)", display: $n, kind: "value", space: true} }
    )
  }

  let wants_subcommand = $command in $_RC_SUBCOMMANDS and $verb == null and not ($partial starts-with "-")
  if (($partial starts-with "-") or $wants_subcommand) and (which carapace | is-not-empty) {
    let result = ^carapace $command nushell $command ...$rest $partial | complete
    let suggestions = try { $result.stdout | from json } catch { [] }
    if not (($suggestions | describe) =~ '^(list|table)') { return [] }
    return (
      $suggestions
      | where {|s| ($s | describe) starts-with "record" and (_remote-completion-clean $s.value?) and (_remote-completion-clean $s.display?) }
      # A display that isn't the flag itself is a value carapace attached to
      # one (`-ocat`), and values like units would come from this host.
      | where {|s| if $wants_subcommand { not ($s.display starts-with "-") } else { $s.display starts-with "-" } }
      | each {|s|
        let word = $s.value | str trim --right
        {word: $word, display: $s.display, kind: (if $wants_subcommand { "command" } else { "flag" }), space: ($s.value ends-with " "), description: ($s.description? | default "")}
      }
    )
  }

  []
}

# How a remote word goes into the local token: inside the user's single
# quotes it only has to survive the remote nushell, and as a bare local word
# it must also survive this one, which would expand a leading `~` or glob.
def _remote-completion-ssh-word [word: string, quoted: bool]: nothing -> any {
  let remote = if $word =~ '^\^[A-Za-z0-9_.+-]+$' { $word } else { _remote-completion-quote $word }
  if ($remote | str contains "'") {
    null
  } else if $quoted or ($remote =~ $_RC_BARE and not ($remote starts-with "~")) {
    $remote
  } else {
    $"'($remote)'"
  }
}

def _remote-completion-ssh [token: record, place: record]: nothing -> any {
  let args = $place.command | skip 1
  let destination = _remote-completion-ssh-destination $args
  if $destination == null or $place.index <= $destination.index { return null }
  # From here on the line is a command for an opted-in host, so nothing goes
  # to carapace, whose answers would describe this machine instead.
  if $place.cursor != $token.span.end { return [] }

  let text = $token.text
  let quoted = $text starts-with "'"
  let content = $text | str replace --regex "^'" ''
  # Double quotes and backticks would need escaping on two levels, and text
  # past a closing quote isn't part of the remote command.
  if ($text =~ '^["`]') or ($content | str contains "'") { return [] }
  let partial = $content | parse --regex '(?<word>\S*)$' | get 0.word
  if $partial =~ '["\x27`$(){}\[\];|\\]' { return [] }
  let kept = $content | str replace --regex '\S*$' ''

  let earlier = $args
  | skip ($destination.index + 1)
  | take ($place.index - $destination.index - 1)
  | each { str replace --regex "^'(.*)'$" '$1' | str replace --regex '^"(.*)"$' '$1' }
  let line = $earlier | append $kept | str join " "
  let words = $line | split row --regex '[|;]' | last | split row --regex '\s+' | where {|w| $w != "" }

  _remote-completion-ssh-candidates $destination.host (_remote-completion-unwrap $words) $partial
  | each {|candidate|
    let inserted = _remote-completion-ssh-word $candidate.word $quoted
    if $inserted != null {
      {
        value: $"(if $quoted { "'" } else { "" })($kept)($inserted)"
        display_override: $candidate.display
        description: ($candidate.description? | default "")
        kind: $candidate.kind
        append_whitespace: $candidate.space
      }
    }
  }
  | compact
}

let _remote_completion_fallback = $env.config.completions.external.completer?

$env.config.completions.external.completer = {|token, place|
  let command = $place.command? | default [] | get --optional 0 | default "" | path basename
  let external = $place.kind? == "external-arg"
  let completions = if $external and $command in $REMOTE_COMPLETION.commands {
    let target = _remote-completion-target $token.text
    if $target != null { _remote-completion-paths $target }
  } else if $external and $command == "ssh" and $REMOTE_COMPLETION.sshCommands {
    _remote-completion-ssh $token $place
  }

  if $completions != null {
    $completions
  } else if $_remote_completion_fallback != null {
    # carapace's completer takes the place record positionally.
    do $_remote_completion_fallback $place
  }
}
