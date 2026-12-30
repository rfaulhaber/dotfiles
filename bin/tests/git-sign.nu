#!/usr/bin/env nu
# Exercises git-sign.nu in throwaway repositories with a throwaway SSH signing
# key, so nothing here reads the real git config or waits for a YubiKey.
#
#   nu bin/tests/git-sign.nu
use std/assert

let script = ($env.CURRENT_FILE | path dirname | path dirname | path join git-sign.nu)
let tmp = (mktemp -d)

hide-env --ignore-errors CLAUDECODE GIT_CONFIG_COUNT
$env.GIT_CONFIG_NOSYSTEM = "1"
$env.GIT_CONFIG_GLOBAL = ($tmp | path join gitconfig)

^ssh-keygen -q -t ed25519 -N "" -f ($tmp | path join key)
$"[user]
  name = Test
  email = test@example.invalid
  signingkey = ($tmp)/key.pub
[init]
  defaultBranch = main
[gpg]
  format = ssh
[gpg \"ssh\"]
  allowedSignersFile = /dev/null
[hook \"signed-commits\"]
  event = pre-push
  command = \"nu '($script)' check-push\"
" | save $env.GIT_CONFIG_GLOBAL

# A checkout whose remote already holds one unsigned commit.
def new-repo [name: string]: nothing -> string {
  let bare = ($tmp | path join $"($name).git")
  let repo = ($tmp | path join $name)
  ^git init -q --bare $bare
  ^git init -q $repo
  cd $repo
  ^git remote add origin $bare
  commit base
  ^git push -q --no-verify -u origin main
  $repo
}

def commit [name: string, --signed] {
  $name | save --force $"($name).txt"
  ^git add $"($name).txt"
  if $signed { ^git commit -q -S -m $name } else { ^git commit -q -m $name }
}

def sha [rev: string]: nothing -> string { ^git rev-parse $rev | str trim }

# The stored commit up to the blank line that ends its headers, and the rest.
def headers [rev: string]: nothing -> string {
  ^git cat-file commit $rev | split row --number 2 "\n\n" | first
}
def message [rev: string]: nothing -> string {
  # `complete` keeps the trailing newline that a plain external call drops.
  ^git cat-file commit $rev | complete | get stdout | split row --number 2 "\n\n" | last
}
def signed [rev: string]: nothing -> bool { (headers $rev) =~ '(?m)^gpgsig' }

def sign [...branches: string]: nothing -> record {
  ^nu $script ...$branches | complete
}
def push [...args: string]: nothing -> record { ^git push ...$args | complete }

print "signs only what needs it"
do {
  cd (new-repo minimal)
  commit one --signed
  commit two
  commit three
  let before = {base: (sha HEAD~3), one: (sha HEAD~2)}
  let result = (sign)
  assert equal $result.exit_code 0 $result.stderr
  assert ($result.stdout | str contains "signed 2 commits on main") $result.stdout
  # Nushell reports a deprecated command here long before it stops working.
  assert not ($result.stderr | str contains "Warning") $result.stderr
  assert equal {base: (sha HEAD~3), one: (sha HEAD~2)} $before
  assert equal ([HEAD HEAD~1 HEAD~2 HEAD~3] | each { signed $in }) [true true true false]
}

print "re-signs descendants of an unsigned commit"
do {
  cd (new-repo descendants)
  commit one
  commit two --signed
  let before = (sha HEAD)
  assert equal (sign).exit_code 0
  assert not equal (sha HEAD) $before
  assert ((signed HEAD) and (signed HEAD~1))
}

print "keeps files, authorship and dates through a hand-resolved merge"
do {
  cd (new-repo content)
  ^git switch -q -c side
  "side" | save --force base.txt
  $env.GIT_AUTHOR_NAME = "Someone Else"
  $env.GIT_AUTHOR_EMAIL = "else@example.invalid"
  $env.GIT_AUTHOR_DATE = "@1600000000 +0530"
  $env.GIT_COMMITTER_DATE = "@1600000100 -0300"
  ^git commit -q -a -m side
  hide-env GIT_AUTHOR_NAME GIT_AUTHOR_EMAIL GIT_AUTHOR_DATE GIT_COMMITTER_DATE
  ^git switch -q main
  "main" | save --force base.txt
  ^git commit -q -a -m mainline
  ^git merge side | complete
  "resolved by hand" | save --force base.txt
  ^git commit -q -a -m merge
  "uncommitted" | save --force base.txt
  "untracked" | save untracked.txt

  let snapshot = {||
    {
      tree: (sha "HEAD^{tree}")
      status: (^git status --porcelain)
      file: (open --raw base.txt)
      log: (^git log --format="%T %an %ae %ad %cn %ce %cd %s" --date=raw)
    }
  }
  let before = (do $snapshot)
  let result = (sign)
  assert equal $result.exit_code 0 $result.stderr
  assert equal (do $snapshot) $before
  assert equal ([HEAD HEAD^1 HEAD^2] | each { signed $in }) [true true true]
}

print "is not fooled by a message that mentions gpgsig"
do {
  cd (new-repo message)
  let text = "subject\n\ngpgsig fake\n\n\ntrailing  \n"
  let id = ($text | ^git commit-tree (sha "HEAD^{tree}") -p HEAD | str trim)
  ^git update-ref refs/heads/main $id
  assert equal (message HEAD) $text
  assert equal (sign).exit_code 0
  assert (signed HEAD)
  assert equal (message HEAD) $text
}

print "keeps stacked branches stacked"
do {
  cd (new-repo stacked)
  ^git switch -q -c lower
  commit one
  ^git switch -q -c upper
  commit two
  let result = (sign lower upper)
  assert equal $result.exit_code 0 $result.stderr
  assert equal (sha upper~1) (sha lower)
  assert ((signed upper) and (signed lower))
}

print "a failed signature moves no branch, and a rerun succeeds"
do {
  cd (new-repo failure)
  ^git switch -q -c lower
  commit one
  ^git switch -q -c upper
  commit two
  let before = [(sha lower) (sha upper)]
  let flaky = ($tmp | path join flaky-signer)
  let counter = ($tmp | path join signer-calls)
  $"#!/bin/sh
echo call >> '($counter)'
[ \"$\(wc -l < '($counter)')\" -lt 2 ] || { echo 'no touch' >&2; exit 1; }
exec ssh-keygen \"$@\"
" | save $flaky
  ^chmod +x $flaky
  ^git config gpg.ssh.program $flaky
  let result = (sign lower upper)
  assert equal $result.exit_code 1
  assert ($result.stderr | str contains "no branches were changed") $result.stderr
  assert equal [(sha lower) (sha upper)] $before
  ^git config --unset gpg.ssh.program
  assert equal (sign lower upper).exit_code 0
  assert ((signed upper) and (signed lower))
}

print "refuses inside a Claude session"
do {
  cd (new-repo claude)
  commit one
  let before = (sha HEAD)
  let result = (with-env {CLAUDECODE: "1"} { sign })
  assert not equal $result.exit_code 0
  assert ($result.stderr | str contains "your own terminal") $result.stderr
  assert equal (sha HEAD) $before
}

print "rejects a missing branch and a detached HEAD"
do {
  cd (new-repo arguments)
  commit one
  let before = (sha HEAD)
  assert not equal (sign main nonexistent).exit_code 0
  ^git switch -q --detach
  assert not equal (sign).exit_code 0
  assert equal (sha main) $before
}

print "a second run changes nothing"
do {
  cd (new-repo rerun)
  commit one
  assert equal (sign).exit_code 0
  let before = (sha HEAD)
  let result = (sign)
  assert equal $result.exit_code 0
  assert ($result.stdout | str contains "nothing to sign") $result.stdout
  assert equal (sha HEAD) $before
}

print "refuses to push unsigned commits until they are signed"
do {
  cd (new-repo push)
  ^git switch -q -c feat
  commit one
  let refused = (push origin feat)
  assert not equal $refused.exit_code 0
  assert ($refused.stderr | str contains "git sign feat") $refused.stderr
  assert ($refused.stderr | str contains $"(^git rev-parse --short HEAD | str trim) one") $refused.stderr
  assert not equal (push ($tmp | path join push.git) feat).exit_code 0
  mkdir hooks
  ^git config core.hooksPath ($env.PWD | path join hooks)
  assert not equal (push origin feat).exit_code 0
  assert equal (sign).exit_code 0
  let accepted = (push origin feat)
  assert equal $accepted.exit_code 0 $accepted.stderr
}

print "names every branch in a refused push and caps the commit list"
do {
  cd (new-repo several)
  for branch in [alpha beta] {
    ^git switch -q -c $branch main
    for n in 1..7 { commit $"($branch)-($n)" }
  }
  let refused = (push origin alpha beta)
  assert ($refused.stderr | str contains "git sign alpha beta") $refused.stderr
  assert ($refused.stderr | str contains "and 4 more") $refused.stderr
}

print "lets branch deletions and tags on pushed commits through"
do {
  cd (new-repo harmless)
  ^git push -q --no-verify origin main:refs/heads/old
  let deleted = (push origin ":old")
  assert equal $deleted.exit_code 0 $deleted.stderr
  ^git tag v1
  let tagged = (push origin v1)
  assert equal $tagged.exit_code 0 $tagged.stderr
}

print "refuses commits it cannot rebuild exactly"
do {
  cd (new-repo merged-tag)
  ^git switch -q -c side
  commit one
  ^git tag -s v1 -m v1
  ^git switch -q main
  commit two
  ^git merge -q --no-ff --no-edit v1
  let before = (sha HEAD)
  assert ((headers HEAD) =~ '(?m)^mergetag ')
  let result = (sign)
  assert equal $result.exit_code 1
  assert ($result.stderr | str contains "mergetag") $result.stderr
  assert ($result.stderr | str contains (^git rev-parse --short HEAD | str trim)) $result.stderr
  assert equal (sha HEAD) $before
}
do {
  cd (new-repo latin1)
  # git rewrites stray bytes as UTF-8 itself unless told the encoding, so the
  # commit without an encoding header has to be written as a raw object.
  let latin1 = 0x[63 61 66 e9 0a]
  let declared = ($latin1 | ^git -c i18n.commitEncoding=ISO-8859-1 commit-tree (sha "HEAD^{tree}") -p HEAD | str trim)
  let raw = ($"(headers HEAD)\n\n" | into binary | bytes add --end $latin1 | ^git hash-object -t commit -w --stdin | str trim)
  for id in [$declared $raw] {
    ^git update-ref refs/heads/main $id
    ^git update-ref -d refs/remotes/origin/main
    let result = (sign)
    assert equal $result.exit_code 1
    assert ($result.stderr | str contains "not UTF-8") $result.stderr
    assert equal (sha HEAD) $id
  }
}

print "refuses in a jj repository"
do {
  cd (new-repo jj)
  commit one
  mkdir .jj
  let before = (sha HEAD)
  let result = (sign)
  assert equal $result.exit_code 1
  assert ($result.stderr | str contains "jj") $result.stderr
  assert equal (sha HEAD) $before
}

print "names the tags and branches left on the unsigned commits"
do {
  cd (new-repo leftovers)
  commit one
  ^git tag -a v1 -m v1
  ^git tag light
  ^git branch other
  let refused = (push origin main v1)
  assert ($refused.stderr | str contains "git sign main") $refused.stderr
  assert ($refused.stderr | str contains "recreate the tag: v1") $refused.stderr
  let result = (sign)
  assert equal $result.exit_code 0 $result.stderr
  let warning = ($result.stderr | lines | where $it =~ "still on the unsigned commits" | first)
  for name in [v1 light other] { assert ($warning | str contains $name) $warning }
  assert not ($warning | str contains main) $warning
  let tag_only = (push origin v1)
  assert ($tag_only.stderr | str contains "git sign <branch>") $tag_only.stderr
}

print "completes only the branches with something to sign"
do {
  cd (new-repo completion)
  ^git branch pushed
  ^git switch -q -c done
  commit one --signed
  ^git switch -q -c feat/buried main
  commit two
  commit "three\twith a tab" --signed
  ^git switch -q -c plain main
  commit four
  # A tag of the same name makes git's own short form of the branch ambiguous.
  ^git tag plain main
  let result = (^nu $script complete-branches | complete)
  assert equal $result.exit_code 0 $result.stderr
  assert equal ($result.stdout | lines) ["feat/buried\tthree with a tab" "plain\tfour"]
  assert equal (sign feat/buried plain).exit_code 0
  assert equal (^nu $script complete-branches | complete).stdout ""
}

rm -r $tmp
print "ok"
