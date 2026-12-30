#!/usr/bin/env nu

# Signs the commits that have not been pushed yet, all in one go, so work
# committed unsigned (by Claude, say) needs one touch of the signing key when
# it lands rather than one per commit. Installed as `git sign`; the same script
# is the global pre-push hook, which refuses to push what is still unsigned.
#
# A signature is part of the commit it signs, so signing gives a commit and all
# its descendants new hashes. Commits on a remote-tracking branch are never
# touched.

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

# The unpushed commits that signing the given refs would rewrite: unsigned ones
# and their descendants.
def stale-commits [refs: list<string>]: nothing -> list<any> {
  commits [...$refs --not --remotes]
  | reduce --fold [] {|commit, stale|
    if $commit.signed and ($commit.parents | all { $in not-in $stale.id? }) {
      $stale
    } else {
      $stale | append $commit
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

# The raw text of a commit. commit-tree writes only the standard headers and
# text messages, so anything else is refused here instead of being lost.
def read-commit [id: string]: nothing -> string {
  let short = $id | str substring 0..<10
  let bytes = ^git cat-file commit $id | into binary
  # Decoding replaces invalid bytes without an error, so compare what comes back.
  let raw = $bytes | decode utf-8
  if ($raw | into binary) != $bytes {
    fail $"commit ($short) is not UTF-8, which git sign cannot rebuild; no branches were changed"
  }
  let extra = $raw
  | split row --number 2 "\n\n"
  | first
  | lines
  | where $it !~ '^ '
  | each { split row " " | first }
  | where $it not-in [tree parent author committer gpgsig gpgsig-sha256]
  | uniq
  if ($extra | is-not-empty) {
    fail $"signing commit ($short) would drop its ($extra | str join ', ') header; no branches were changed"
  }
  $raw
}

# Recreate a commit with a signature. It is rebuilt from its own tree instead of
# rebased, so hand-resolved merges cannot conflict again and the working tree is
# never involved. Returns null when signing fails.
def sign-commit [commit: string, parents: list<string>]: nothing -> any {
  let raw = $commit | split row --number 2 "\n\n"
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

  # jj follows a commit by its change id, so a rewrite behind its back looks
  # like an abandoned commit and jj moves its working copy off the branch.
  let common = ^git rev-parse --path-format=absolute --git-common-dir | complete
  if $common.exit_code != 0 { fail ($common.stderr | str trim) }
  if ($common.stdout | str trim | path dirname | path join .jj | path exists) {
    fail "this is a jj repository; sign with `jj sign` so jj keeps track of the commits"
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

  let stale = stale-commits $tips.ref
  if ($stale | is-empty) {
    print "nothing to sign"
    return
  }
  let stale = $stale | insert raw {|commit| read-commit $commit.id }

  let label = $"($stale | length) commit(if ($stale | length) != 1 { 's' }) on ($branches | str join ', ')"
  print -e $"signing ($label); touch the key when it blinks"
  mut signed = {}
  for commit in $stale {
    let done = $signed
    let new = sign-commit $commit.raw ($commit.parents | each {|parent| $done | get --optional $parent | default $parent })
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

  let left = ^git for-each-ref --format="%(refname:short)|%(objectname)|%(*objectname)" refs/heads refs/tags
  | lines
  | split column "|" name id peeled
  | where {|ref| $ref.id in ($done | columns) or $ref.peeled in ($done | columns) }
  if ($left | is-not-empty) {
    print -e $"still on the unsigned commits: ($left.name | str join ', ')"
  }
}

# Branches with something to sign, as the `value<tab>description` lines that
# carapace reads completions from.
def "main complete-branches" [] {
  # A branch is worth signing exactly when its tip would be rewritten.
  let stale = stale-commits [--branches] | get id?
  # refname:short would print heads/<name> for a branch that shares a tag's name.
  let branches = ^git for-each-ref --format="%(objectname)%09%(refname:lstrip=2)%09%(contents:subject)" refs/heads
  | lines
  | split column --number 3 "\t" id name subject
  | where id in $stale
  for branch in $branches {
    print $"($branch.name)\t($branch.subject | str replace --all "\t" ' ')"
  }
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
  # HEAD is the current branch, which `git sign` takes by default.
  let hint = if ($branches | is-empty) and "HEAD" not-in $pushes.local_ref { ["<branch>"] } else { $branches }
  print -e $"run: ([git sign ...$hint] | str join ' ')"
  let tags = $pushes.local_ref | where $it starts-with "refs/tags/" | str replace "refs/tags/" ""
  if ($tags | is-not-empty) {
    print -e $"a tag stays on the unsigned commit, so afterward recreate the tag: ($tags | str join ', ')"
  }
  exit 1
}
