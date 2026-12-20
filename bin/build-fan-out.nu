#!/usr/bin/env nu

# Build every host's system toplevel and exit nonzero if any failed, so the
# result can gate a deploy. Name hosts to build a subset:
# `nu bin/build-fan-out.nu atlas vulcan`.

const default_hosts = [hyperion atlas vulcan janus pallas hecate prometheus]

def toplevel [host: string]: nothing -> string {
  $".#nixosConfigurations.($host).config.system.build.toplevel"
}

def main [...hosts: string, --sequential] {
  let hosts = if ($hosts | is-empty) { $default_hosts } else { $hosts }

  # Sequential builds stream nix's output. Parallel ones capture it, since
  # interleaved logs from several builds are unreadable, and print only the
  # failures' tails.
  let results = if $sequential {
    $hosts | each {|host|
      print $"Building ($host)"
      let ok = try { ^nix build --no-link (toplevel $host); true } catch { false }
      {host: $host, ok: $ok, log: ""}
    }
  } else {
    $hosts | par-each {|host|
      let r = ^nix build --no-link (toplevel $host) | complete
      {host: $host, ok: ($r.exit_code == 0), log: $r.stderr}
    }
  }

  let failed = $results | where not ok
  for f in $failed {
    print -e $"── ($f.host) failed ──"
    if ($f.log | is-not-empty) {
      print -e ($f.log | lines | last 30 | str join "\n")
    }
  }

  let built = $results | where ok | get host
  print $"built: ($built | str join ' ')"
  if ($failed | is-not-empty) {
    print -e $"failed: ($failed | get host | str join ' ')"
    exit 1
  }
}
