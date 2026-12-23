#!/usr/bin/env nu

# Signs the commits that have not been pushed yet, all in one go, so work
# committed unsigned (by Claude, say) needs one touch of the signing key when
# it lands rather than one per commit. Installed as `git sign`; the same script
# is the global pre-push hook, which refuses to push what is still unsigned.
#
# A signature is part of the commit it signs, so signing gives a commit and all
# its descendants new hashes. Commits already on a remote are never touched.

def fail [message: string] {
  print -e $message
  exit 1
}

# The commits a rev-list selection yields, parents before children. Headers
# only: rev-list indents the message and may carry any encoding, which latin1
# decodes without failing.
def commits [revs: list<string>]: nothing -> table<id: string, parents: list<string>, signed: bool> {
  let listing = ^git rev-list --topo-order --reverse --header ...$revs | complete
  if $listing.exit_code != 0 { fail ($listing.stderr | into string | str trim) }
  $listing.stdout
  | into binary
  | decode iso-8859-1
  | split row (char nul)
  | where ($it | str trim | is-not-empty)
  | each {|record|
    let headers = $record | split row --number 2 "\n\n" | first | lines
    {
      id: ($headers | first)
      parents: ($headers | where $it starts-with "parent " | each { str substring 7.. })
      signed: ($headers | any { $in starts-with "gpgsig" })
    }
  }
}

# `author Some Name <mail> 1600000000 +0530` as the environment git reads it from.
def identity [headers: list<string>, role: string]: nothing -> record {
  let who = $headers
  | where $it starts-with $"($role) "
  | first
  | parse --regex '^\w+ (?<name>.*?) ?<(?<email>.*)> (?<date>\d+ [+-]\d+)$'
  | first
  let prefix = $"GIT_($role | str uppercase)"
  {
    $"($prefix)_NAME": $who.name
    $"($prefix)_EMAIL": $who.email
    $"($prefix)_DATE": $"@($who.date)"
  }
}

# Recreate a commit with a signature. It is rebuilt from its own tree instead of
# rebased, so hand-resolved merges cannot conflict again and the working tree is
# never involved. Returns null when signing fails.
def sign-commit [id: string, parents: list<string>]: nothing -> any {
  let raw = ^git cat-file commit $id | complete | get stdout | split row --number 2 "\n\n"
  let headers = $raw | first | lines
  let tree = $headers | first | str substring 5..
  let parent_args = $parents | each {|parent| [-p $parent] } | flatten
  let result = with-env ((identity $headers author) | merge (identity $headers committer)) {
    $raw | last | ^git commit-tree -S ...$parent_args $tree | complete
  }
  if $result.exit_code != 0 {
    print -e ($result.stderr | str trim)
    return null
  }
  $result.stdout | str trim
}

# Sign every unpushed, unsigned commit on the given branches.
def main [
  ...branches: string # Branches to sign; defaults to the current one
] {
  if $env.CLAUDECODE? != null {
    fail "git sign waits for a touch of the signing key; run it in your own terminal"
  }

  let branches = if ($branches | is-empty) {
    let head = ^git symbolic-ref --quiet --short HEAD | complete
    if $head.exit_code != 0 { fail "not on a branch; name the branches to sign" }
    [($head.stdout | str trim)]
  } else {
    $branches | uniq
  }
  let tips = $branches | each {|branch|
    let ref = $"refs/heads/($branch)"
    let tip = ^git rev-parse --verify --quiet $ref | complete
    if $tip.exit_code != 0 { fail $"no such branch: ($branch)" }
    {ref: $ref, id: ($tip.stdout | str trim)}
  }

  let stale = commits [...$tips.ref --not --remotes]
  | reduce --fold [] {|commit, stale|
    if $commit.signed and ($commit.parents | all { $in not-in $stale.id? }) {
      $stale
    } else {
      $stale | append $commit
    }
  }
  if ($stale | is-empty) {
    print "nothing to sign"
    return
  }

  let label = $"($stale | length) commit(if ($stale | length) != 1 { 's' }) on ($branches | str join ', ')"
  print -e $"signing ($label); touch the key when it blinks"
  mut signed = {}
  for commit in $stale {
    let done = $signed
    let new = sign-commit $commit.id ($commit.parents | each {|parent| $done | get --optional $parent | default $parent })
    if $new == null { fail "no branches were changed; run git sign again" }
    $signed = $signed | insert $commit.id $new
  }

  # One transaction, checked against the old tips, so a branch that moved in the
  # meantime stops all of them.
  let done = $signed
  let moved = $tips
  | where id in ($done | columns)
  | each {|tip| $"update ($tip.ref) ($done | get $tip.id) ($tip.id)\n" }
  | str join
  | ^git update-ref -m "sign: add signatures" --stdin
  | complete
  if $moved.exit_code != 0 {
    print -e ($moved.stderr | str trim)
    fail "no branches were changed; run git sign again"
  }
  print $"signed ($label)"
}

# pre-push hook: refuse unsigned commits that no remote has yet. git names the
# refs on stdin, which is read as a file because the shebang lacks `--stdin`.
def "main check-push" [
  remote: string # Remote name, or its URL when pushed to directly
  url: string
] {
  let pushes = open --raw /dev/stdin
  | lines
  | parse "{local_ref} {local_id} {remote_ref} {remote_id}"
  | where local_id !~ '^0+$'
  if ($pushes | is-empty) { return }

  # What a bare URL holds has no remote-tracking branch, only the id git reports.
  let known = $pushes.remote_id | where {|id|
    $id !~ '^0+$' and (^git cat-file -e $id | complete).exit_code == 0
  }
  let unsigned = commits [...$pushes.local_id --not --remotes ...$known] | where not signed
  if ($unsigned | is-empty) { return }

  print -e $"refusing to push unsigned commits to ($remote):"
  ^git log --no-walk=unsorted --format="  %h %s" ...($unsigned.id | first 10) | print -e $in
  if ($unsigned | length) > 10 { print -e $"  and (($unsigned | length) - 10) more" }
  let branches = $pushes.local_ref | where $it starts-with "refs/heads/" | str replace "refs/heads/" ""
  fail $"run: ([git sign ...$branches] | str join ' ')"
}
