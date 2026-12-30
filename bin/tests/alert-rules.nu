#!/usr/bin/env nu
# Checks atlas's Prometheus alert rules, runs them against the cases in
# nix/hosts/atlas/alert_rules_test.yml and reboot_rules_test.yml, and checks which
# Alertmanager receiver alerts are routed to.
#
#   nu bin/tests/alert-rules.nu

let root = ($env.CURRENT_FILE | path dirname | path dirname | path dirname)
let cases = (
  [alert_rules_test.yml reboot_rules_test.yml]
  | each {|name| $root | path join nix hosts atlas $name }
)
let services = $"($root)#nixosConfigurations.atlas.config.modules.linux.oci.services"

# An alert with these labels must reach this receiver.
let routes = [
  [labels, receiver];
  [[severity=notice host=atlas], notice]
  [[severity=notice host=janus], notice]
  [[severity=critical host=janus], janus]
  [[severity=critical host=vulcan], ntfy]
]

def promtool [...args: string] {
  ^nix shell nixpkgs#prometheus.cli --command promtool ...$args
}

def amtool [...args: string] {
  ^nix shell nixpkgs#prometheus-alertmanager --command amtool ...$args
}

let evaluated = (
  ^nix eval --json $services --apply 's: {groups = s.prometheus.ruleGroups; alertmanager = s.alertmanager.settings;}'
  | from json
)
let groups = $evaluated.groups
# The settings hold sops-nix placeholders where the secrets go, which amtool
# rejects as URLs.
let alertmanager = (
  $evaluated.alertmanager
  | to json
  | str replace --all --regex '<SOPS:[^>]*>' 'https://example.invalid'
)
let dir = (mktemp -d)
let rules = ($dir | path join rules.yml)
let config = ($dir | path join alertmanager.yml)
try {
  # JSON is valid YAML.
  {groups: $groups} | to json | save $rules
  promtool check rules $rules

  $alertmanager | save $config
  let misrouted = (
    $routes
    | each {|route|
      let got = (amtool config routes test $"--config.file=($config)" ...$route.labels | str trim)
      $route | insert got $got
    }
    | where {|route| $route.got != $route.receiver }
  )
  for route in $misrouted {
    print -e $"($route.labels | str join ' ') went to ($route.got), not ($route.receiver)"
  }

  # promtool makes every case repeat an alert's annotations, so the cases run
  # against the rules without them.
  let bare = ($groups | update rules { reject --optional annotations })
  {groups: $bare} | to json | save --force $rules
  # rule_files is resolved against the directory of the file that names it.
  cp ...$cases $dir
  promtool test rules ...($cases | each {|file| $dir | path join ($file | path basename) })

  # Raised only here so that one run reports both routes and rules.
  if ($misrouted | is-not-empty) {
    error make {msg: $"($misrouted | length) of ($routes | length) routes went to the wrong receiver"}
  }
} finally {
  rm -r $dir
}
