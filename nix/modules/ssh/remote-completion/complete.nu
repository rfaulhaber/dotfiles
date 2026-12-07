# Completes `host:path` arguments of scp, rsync and sftp from the remote host's
# filesystem, and passes every other completion to the external completer
# configured before this file is sourced (carapace).
#
# The remote end is a forced-command key that only lists directories. The path
# travels to it as JSON on stdin, never through a remote shell, and nothing it
# sends back is trusted: names are re-checked and quoted here before they reach
# the command line. REMOTE_COMPLETION is defined by the Nix module ahead of
# this file.

def _remote-completion-clean [text: any]: nothing -> bool {
  ($text | describe) == "string" and $text !~ '[\x00-\x1f\x7f]'
}

# Quote a value so the command line parses it back to the same string. A JSON
# string is also a valid nushell double-quoted string once control characters
# are ruled out.
def _remote-completion-quote [text: string]: nothing -> string {
  if $text =~ '^[A-Za-z0-9_@%+=:,./~-]+$' { $text } else { $text | to json }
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

def _remote-completion-list [target: record]: nothing -> list<any> {
  let c = $REMOTE_COMPLETION
  # -F none keeps ~/.ssh/config out of it: no agent, no fallback to a login
  # key, and a control socket that no ordinary ssh session will pick up.
  let ssh_args = [
    -F none -T
    -o BatchMode=yes
    -o IdentitiesOnly=yes -o IdentityAgent=none -o $"IdentityFile=($c.keyFile)"
    -o StrictHostKeyChecking=yes -o UpdateHostKeys=no -o UserKnownHostsFile=/dev/null
    -o $"GlobalKnownHostsFile=($c.knownHosts)" -o $"HostKeyAlias=($target.host.hostKeyAlias)"
    -o $"ConnectTimeout=($c.timeout)" -o ServerAliveInterval=1 -o ServerAliveCountMax=2
    -o ControlMaster=auto -o $"ControlPath=($c.controlPath)" -o ControlPersist=60s
    -o LogLevel=QUIET
    -p ($target.host.port | into string) -l $c.user $target.host.hostName
    # Ignored by the forced command; an unrestricted login would fail on it
    # instead of reading the request as shell input.
    remote-path-list
  ]
  # ConnectTimeout bounds only the handshake. This also bounds a listing that
  # hangs, such as one on a suspended pool.
  let result = {dir: $target.dir, prefix: $target.prefix}
  | to json -r
  | run-external $c.timeoutBin ...["--kill-after=1" $"($c.timeout)s" $c.ssh ...$ssh_args]
  | complete
  if $result.exit_code != 0 { return [] }

  let entries = try { $result.stdout | from json } catch { [] }
  if not (($entries | describe) =~ '^(list|table)') { return [] }

  let login = if $target.user == "" { "" } else { $"($target.user)@" }
  $entries
  | where {|e|
    (($e | describe) starts-with "record") and (_remote-completion-clean $e.name?) and (($e.dir? | describe) == "bool") and $e.name !~ '/' and $e.name not-in ["" "." ".."] and ($e.name | str starts-with $target.prefix)
  }
  | first $c.maxEntries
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

let _remote_completion_fallback = $env.config.completions.external.completer?

$env.config.completions.external.completer = {|token, place|
  let command = $place.command? | default [] | get --optional 0 | default "" | path basename
  let target = if $place.kind? == "external-arg" and $command in $REMOTE_COMPLETION.commands {
    _remote-completion-target $token.text
  }

  if $target != null {
    _remote-completion-list $target
  } else if $_remote_completion_fallback != null {
    # carapace's completer takes the place record positionally.
    do $_remote_completion_fallback $place
  }
}
