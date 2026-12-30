#!/usr/bin/env nu
# Checks atlas's Prometheus alert rules and runs them against the cases in
# nix/hosts/atlas/alert_rules_test.yml.
#
#   nu bin/tests/alert-rules.nu

let root = ($env.CURRENT_FILE | path dirname | path dirname | path dirname)
let cases = ($root | path join nix hosts atlas alert_rules_test.yml)
let services = $"($root)#nixosConfigurations.atlas.config.modules.linux.oci.services"

def promtool [...args: string] {
  ^nix shell nixpkgs#prometheus.cli --command promtool ...$args
}

let groups = (^nix eval --json $"($services).prometheus.ruleGroups" | from json)
let dir = (mktemp -d)
let rules = ($dir | path join rules.yml)
try {
  # JSON is valid YAML.
  {groups: $groups} | to json | save $rules
  promtool check rules $rules

  # promtool makes every case repeat an alert's annotations, so the cases run
  # against the rules without them.
  let bare = ($groups | update rules { reject --optional annotations })
  {groups: $bare} | to json | save --force $rules
  # rule_files is resolved against the directory of the file that names it.
  cp $cases ($dir | path join cases.yml)
  promtool test rules ($dir | path join cases.yml)
} finally {
  rm -r $dir
}
