#!/usr/bin/env nu

# Refresh registry digests for every entry in each host's oci-images.json.
# Walks the JSON to find leaf records containing both "version" and "digest",
# looks up each entry's repository via `nix eval` against the host config,
# fetches the current registry digest with skopeo, and rewrites the JSON in
# place when digests have moved. After rewriting, evaluates each affected
# host's toplevel as a sanity check.
#
# Entries pinned to an explicit version get a second, read-only check: the
# registry's tag list is scanned for a newer release on the same tag line.
# A digest refresh can never move those pins — that is the point of pinning —
# so without this a pinned service drifts years behind in total silence.
# The `update` subcommand is how a pin is then moved deliberately: it rewrites
# version and digest together, so the two can never disagree.
#
# Usage:
#   update-oci-digests.nu [host ...]
#       Refresh every digest (all hosts when none are named).
#   update-oci-digests.nu update <host>.<path> [version]
#       Bump one pinned entry, addressed by the dotted path the newer-version
#       warning prints (e.g. janus.pangolin.images.pangolin). Without a
#       version, moves to the newest upstream tag of the same shape; with
#       one, pins exactly that tag. Honors DRY_RUN; writes no reports.
#   update-oci-digests.nu update-all [host ...] [--allow-major]
#       Bump every pinned entry (on the named hosts, or all) to the newest
#       tag on its current major in one pass. Database images and new majors
#       are only listed, for `update` to take one at a time. Honors DRY_RUN.
#
# This script does NOT touch git — it leaves modified files in the working
# tree for the caller (a CI follow-up step, or a human running locally) to
# review and commit. See .github/scripts/commit-oci-digests.nu for the CI
# git side.
#
# Env:
#   DRY_RUN — when "true", print proposed changes without writing files
#             or evaluating. The version check still runs; it only reads.
#   OCI_REPORT_DIR — any writable dir; receives oci-changes.json,
#                    oci-fetch-failures.json, oci-validation-failures.json
#                    and oci-version-warnings.json. Defaults to the cwd.
#
# Outputs (via $env.GITHUB_OUTPUT):
#   changed        — "true" if any digest moved
#   date           — UTC date stamp for downstream branch/PR naming
#   fetch_failures — count of entries whose repo or tag would not resolve
#   newer_versions — count of pinned entries with a newer upstream version

let dry_run = ($env.DRY_RUN? | default "false") == "true"

# skopeo >= 1.23 refuses to parse the legacy v1 /etc/containers/registries.conf
# that the NixOS `virtualisation.containers` module still emits. Every repo in
# oci-images.json is fully qualified, so the search-registries list is never
# consulted — point skopeo at a minimal valid v2 file to sidestep the host's.
let registries_conf = $nu.temp-dir | path join "oci-digests-registries.conf"
'unqualified-search-registries = ["docker.io"]' | save -f $registries_conf
$env.CONTAINERS_REGISTRIES_CONF = $registries_conf

# Without REGISTRY_AUTH_FILE or XDG_RUNTIME_DIR, skopeo's credential lookup
# falls back to /run/containers/<uid>/auth.json, and on a root-podman host
# that directory is 0700 root — a non-root run (e.g. the DynamicUser CI
# runner) gets EACCES, which skopeo treats as fatal, unlike ENOENT. Point it
# at a nonexistent file: every repo here is public, anonymous is correct.
$env.REGISTRY_AUTH_FILE = $nu.temp-dir | path join "oci-digests-auth.json"

# Walk a parsed JSON tree and yield {path, version, digest} for every leaf
# record that has both "version" and "digest" keys. Path is a list of
# attribute names (e.g. ["immich" "postgres" "image"]).
def find-image-specs [tree, prefix: list<any> = []] {
    if (($tree | describe) | str starts-with "record") {
        let cols = $tree | columns
        if ("version" in $cols) and ("digest" in $cols) {
            [
                {path: $prefix, version: $tree.version, digest: $tree.digest}
            ]
        } else {
            $cols
            | each {|k| find-image-specs ($tree | get $k) ($prefix ++ [$k]) }
            | flatten
        }
    } else {
        []
    }
}

# Replace the leaf at `path` inside `tree` with `value`. Walks the tree
# rather than relying on cell-path syntax so attribute names with dashes
# (e.g. "calibre-web-auto") work without quoting.
def deep-set [tree, path: list<any>, value] {
    if ($path | is-empty) {
        $value
    } else {
        let key = $path | first
        let rest = $path | skip 1
        $tree | upsert $key (deep-set ($tree | get $key) $rest $value)
    }
}

# Look up the module-defined repository for an image at services.<path>.
# Each path segment is double-quoted so dashes (calibre-web-auto, wolf-den)
# and reserved-looking names parse correctly in nix attribute expressions.
# Returns {ok, repository, error} rather than raising, so one unresolvable
# entry cannot abort the whole run — see the failure handling in main.
def query-repo [host: string, path: list<any>] {
    let segments = $path | each {|p| $'"($p)"' } | str join "."
    let attr = $".#nixosConfigurations.($host).config.modules.linux.oci.services.($segments)"
    let result = (^nix eval --json $attr | complete)
    if $result.exit_code != 0 {
        {ok: false, repository: null, error: $"nix eval failed for ($attr): ($result.stderr | str trim)"}
    } else {
        {ok: true, repository: ($result.stdout | from json | get repository), error: null}
    }
}

# The tag a leaf's digest must be fetched for is not always its bare
# `version`: GPU-variant images get a suffix appended at render time
# (mkGpuImage turns immich-ml's version "release" into tag
# "release-openvino" on an intel host). Rather than re-deriving per-module
# suffix rules, read the host's rendered container definitions — the exact
# references podman will pull — and take the tag from the reference whose
# repository and digest match the leaf.
def rendered-images [host: string] {
    let attr = $".#nixosConfigurations.($host).config.virtualisation.oci-containers.containers"
    let result = (^nix eval --json $attr --apply "builtins.mapAttrs (_: c: c.image)" | complete)
    if $result.exit_code != 0 {
        print -e $"WARN: could not read rendered containers for ($host); falling back to bare version tags: ($result.stderr | str trim)"
        []
    } else {
        $result.stdout | from json | values
    }
}

# Entries with no rendered match fall back to the bare version — that covers
# pinned services the host currently disables, at the cost of fetching the
# unsuffixed tag for a *disabled* GPU service. An enabled one always matches.
def resolve-tag [rendered: list<string>, repo: string, spec] {
    let hits = ($rendered | where {|r|
        ($r | str starts-with $"($repo):") and ($r | str ends-with $"@($spec.digest)")
    })
    if ($hits | is-empty) {
        $spec.version
    } else {
        $hits | first | str substring (($repo | str length) + 1).. | split row "@" | first
    }
}

# Evaluate a host's toplevel derivation path — the cheapest check that a
# rewritten oci-images.json still yields a buildable configuration.
def eval-toplevel [host: string] {
    let result = (
        ^nix eval --raw $".#nixosConfigurations.($host).config.system.build.toplevel.drvPath"
        | complete
    )
    {ok: ($result.exit_code == 0), stderr: $result.stderr}
}

# Resolve the current manifest digest of repo:tag against the registry.
# Digests the raw top-level manifest (the multi-arch index, when there is one)
# rather than using `skopeo inspect --format {{.Digest}}`: a non-raw inspect
# must also resolve the index to the *running* platform's image, which fails
# outright on macOS since no image ships a darwin variant. The raw digest is
# platform-independent and is what the stored digests already are.
# Returns {ok, digest, error} rather than raising: upstreams retire tags
# unilaterally (recyclarr dropped :latest mid-8.x), and a tag that no longer
# exists must not be able to freeze every other host's refresh.
def fetch-digest [repo: string, tag: string] {
    let url = $"docker://($repo):($tag)"
    let result = (^skopeo inspect --raw $url | complete)
    if $result.exit_code != 0 {
        return {ok: false, digest: null, error: $"skopeo inspect failed for ($url): ($result.stderr | str trim)"}
    }
    # manifest-digest only reads from a file; it also handles the signed
    # schema1 case where the digest is not a plain sha256 of the bytes.
    let manifest = (mktemp -t oci-manifest.XXXXXX)
    $result.stdout | save -f $manifest
    let digest = (^skopeo manifest-digest $manifest | complete)
    rm -f $manifest
    if $digest.exit_code != 0 {
        {ok: false, digest: null, error: $"skopeo manifest-digest failed for ($url): ($digest.stderr | str trim)"}
    } else {
        {ok: true, digest: ($digest.stdout | str trim), error: null}
    }
}

# --- Newer-version detection for pinned tags ---
#
# Container tags are not semver and cannot be parsed as such: the fleet pins
# "17.2-alpine", "v3.4.0", "14-vectorchord0.4.3-pgvectors0.2.0" and bare "8".
# Instead each tag is reduced to a *shape* — every digit run replaced by "#" —
# and only tags sharing a shape are compared, positionally, on the integers
# they contain. Identical shapes therefore always yield equal-length number
# lists, which is what makes the comparison total.
#
# Shape matching buys three properties that a looser comparison loses:
#   - variant lines stay apart: "17.2-alpine" (#.#-alpine) never compares
#     against "17.2-alpine3.16" (#.#-alpine#.#), which is a different image
#   - the pin's own precision is honoured: recyclarr's "8" (#) is measured
#     against "9", not "8.4.1" — tag 8 already floats onto 8.4.1, so the only
#     news worth reporting there is a new major
#   - floating tags exclude themselves, having no leading digit run at all
#
# The cost is under-reporting when upstream renames a tag component (immich's
# postgres went "-pgvectors" to "-pgvector", a shape change), which is the
# right way to be wrong: a missed warning is noise-free, a false one is not.

def tag-shape [tag: string] {
    $tag | str replace --all --regex '\d+' '#'
}

def tag-nums [tag: string] {
    $tag | parse --regex '(?<n>\d+)' | get n | each {|x| $x | into int }
}

# Only tags that *lead* with a version are pins. This rejects "latest",
# "release-openvino" and "nightly", but also "main-20260101", where the digits
# are a build stamp rather than a version to compare.
def pinned-tag? [tag: string] {
    (tag-shape $tag) =~ '^v?#'
}

# Callers must pass number lists of equal length — guaranteed by only ever
# comparing tags of the same shape.
def version-gt [a: list<int>, b: list<int>] {
    for i in 0..<($a | length) {
        let x = ($a | get $i)
        let y = ($b | get $i)
        if $x > $y {
            return true
        } else if $x < $y {
            return false
        }
    }
    false
}

# Returns {ok, tags, error}. Like fetch-digest, a failure is carried rather
# than raised: this whole check is advisory, and a registry that refuses a
# tag listing must not cost the run its digest refresh.
def list-tags [repo: string] {
    let result = (^skopeo list-tags $"docker://($repo)" | complete)
    if $result.exit_code != 0 {
        {ok: false, tags: [], error: $"skopeo list-tags failed for ($repo): ($result.stderr | str trim)"}
    } else {
        {ok: true, tags: ($result.stdout | from json | get Tags), error: null}
    }
}

# Greatest same-shape tag above `tag`, plus how many there are. Returns null
# when the pin is already current.
def newer-than [
    tags: list<string>
    tag: string
    --same-major # only consider tags whose leading number matches `tag`'s
] {
    let shape = (tag-shape $tag)
    let current = (tag-nums $tag)
    let newer = ($tags | where {|t|
        let nums = (tag-nums $t)
        (tag-shape $t) == $shape and (version-gt $nums $current) and ((not $same_major) or ($nums | first) == ($current | first))
    })
    if ($newer | is-empty) {
        null
    } else {
        let latest = ($newer | reduce --fold ($newer | first) {|t, acc|
            if (version-gt (tag-nums $t) (tag-nums $acc)) { $t } else { $acc }
        })
        {latest: $latest, count: ($newer | length)}
    }
}

# --- Main ---

def main [...hosts: string]: nothing -> nothing {
  let canonical_hosts = (
    ls nix/hosts/*/oci-images.json
        | each { |f|
            {host: ($f.name | path dirname | path basename), file: $f.name}
    })

    let hosts = if (not ($hosts | is-empty)) {
      $hosts
        | reduce --fold [] {|it, acc|
            let pred = { $in.host == $it }
            if ($it in ($canonical_hosts | get host)) {
              let host_info = $canonical_hosts | where $pred
              $acc | append $host_info
            }
        }
    } else {
      $canonical_hosts
    }

    # Each entry yields a "change", "unchanged" or "failure" record. Failures
    # are carried rather than raised: an entry can stop resolving for reasons
    # entirely outside this repo — an upstream retiring a tag is enough — and
    # aborting there would discard every other host's already-computed
    # digests, including hosts not yet inspected. Unchanged entries are kept
    # (rather than dropped as null) because a pinned tag whose digest never
    # moves is precisely what the newer-version check needs to see.
    let per_host = ($hosts | each { |h|
    print $"=== Inspecting ($h.host) ==="
    let manifest = (open $h.file)
    let specs = (find-image-specs $manifest)
    let rendered = (rendered-images $h.host)
    print $"  ($specs | length) image\(s\) declared"

    let host_results = ($specs | par-each { |s|
        let path_str = $s.path | str join "."
        let repo_result = (query-repo $h.host $s.path)
        if not $repo_result.ok {
            print $"  FAIL    ($path_str): ($repo_result.error)"
            {
                kind: "failure"
                host: $h.host
                path: $s.path
                repo: null
                version: $s.version
                error: $repo_result.error
            }
        } else {
            let repo = $repo_result.repository
            let tag = (resolve-tag $rendered $repo $s)
            let fetched = (fetch-digest $repo $tag)
            if not $fetched.ok {
                print $"  FAIL    ($path_str): ($fetched.error)"
                {
                    kind: "failure"
                    host: $h.host
                    path: $s.path
                    repo: $repo
                    version: $s.version
                    error: $fetched.error
                }
            } else if $fetched.digest == $s.digest {
                {
                    kind: "unchanged"
                    host: $h.host
                    path: $s.path
                    repo: $repo
                    version: $s.version
                    tag: $tag
                }
            } else {
                print $"  CHANGE  ($path_str): ($s.digest | str substring 0..19)… → ($fetched.digest | str substring 0..19)…"
                {
                    kind: "change"
                    host: $h.host
                    path: $s.path
                    repo: $repo
                    version: $s.version
                    tag: $tag
                    old_digest: $s.digest
                    new_digest: $fetched.digest
                }
            }
        }
    })

    let host_changes = ($host_results | where kind == "change")

    if (not ($host_changes | is-empty)) and (not $dry_run) {
        let new_manifest = ($host_changes | reduce -f $manifest { |c, m|
        deep-set $m ($c.path ++ ["digest"]) $c.new_digest
        })
        $new_manifest | to json --indent 2 | save -f $h.file
    }

    {attempted: ($specs | length), results: $host_results}
    })

    let all_results = ($per_host | get results | flatten)
    let attempted = ($per_host | reduce --fold 0 {|it, acc| $acc + $it.attempted})

    let all_changes = ($all_results | where kind == "change")
    let fetch_failures = ($all_results | where kind == "failure")

    print ""
    let output_file = $env.GITHUB_OUTPUT? | default "/dev/null"
    # Defaults to /tmp, not the CWD: the documented way to run this by hand is
    # from the repo root, and dropping report JSON there leaves untracked files
    # sitting beside the very diff you are meant to review. CI always sets this.
    let report_dir = $env.OCI_REPORT_DIR? | default "/tmp"
    mkdir $report_dir

    # Written before the no-changes early exit: an entry that never resolves
    # produces no change, so this is the only record that it was even tried.
    $fetch_failures | to json | save -f $"($report_dir)/oci-fetch-failures.json"

    if (not ($fetch_failures | is-empty)) {
        error $"($fetch_failures | length) image\(s\) failed to resolve — these are NOT refreshed:"
        for f in $fetch_failures {
            let path_str = ($f.path | str join ".")
            print $"     ($f.host) ($path_str): ($f.error)"
        }
        print ""
    }

    # A few entries failing is upstream churn and belongs in the report the PR
    # renders. Every entry failing at once cannot be — it means skopeo, the
    # registries.conf workaround, or registry egress is broken. Without this
    # that scenario yields no diff and reads as a quiet, healthy no-change run.
    if ($attempted > 0) and (($fetch_failures | length) == $attempted) {
        print -e $"All ($attempted) image\(s\) failed to resolve — this is a tooling or network failure, not upstream churn."
        exit 1
    }

    # Runs ahead of every early exit below, and regardless of DRY_RUN: a pinned
    # tag produces no digest movement by design, so the weeks where this has
    # something to say are exactly the weeks that otherwise print "No digest
    # updates." and stop.
    let pinned = ($all_results
        | where kind != "failure"
        | where {|r| pinned-tag? $r.tag })

    # One tag listing per repository, not per entry: postgres alone is pinned
    # at three different tags across the fleet, and podman-exporter at the same
    # tag on three hosts.
    let tag_lists = ($pinned
        | get repo
        | uniq
        | par-each {|repo| {repo: $repo, result: (list-tags $repo)} }
        | reduce --fold {} {|it, acc| $acc | upsert $it.repo $it.result })

    # A repo whose tags cannot be listed contributes no warnings, which is
    # indistinguishable from a pin that is current. Say so rather than let the
    # check rot into a permanent all-clear.
    for entry in ($tag_lists | transpose repo result | where {|e| not $e.result.ok }) {
        print -e $"WARN: version check skipped for ($entry.repo): ($entry.result.error)"
    }

    let version_warnings = ($pinned | each {|p|
        let listing = ($tag_lists | get $p.repo)
        if not $listing.ok {
            null
        } else {
            let newer = (newer-than $listing.tags $p.tag)
            if $newer == null {
                null
            } else {
                {
                    host: $p.host
                    path: $p.path
                    repo: $p.repo
                    tag: $p.tag
                    latest: $newer.latest
                    newer_count: $newer.count
                }
            }
        }
    } | compact)

    $version_warnings | to json | save -f $"($report_dir)/oci-version-warnings.json"

    if (not ($version_warnings | is-empty)) {
        warn $"($version_warnings | length) pinned image\(s\) have a newer upstream version — a digest refresh cannot move these:"
        for w in $version_warnings {
            let path_str = ($w.path | str join ".")
            print $"     ($w.host).($path_str): ($w.repo):($w.tag) → ($w.latest) \(($w.newer_count) newer tag\(s\)\)"
        }
        print "   Bump one with: nu bin/update-oci-digests.nu update <host>.<path> [version]"
        print "   or every same-major one with: nu bin/update-oci-digests.nu update-all [host ...]"
        print ""
    }

    # The job summary is written here rather than from the PR step because the
    # PR step only runs when a digest moved. A stale pin is most likely to show
    # up in a week with no diff at all, where this is the only surface it has.
    if (not ($version_warnings | is-empty)) {
        let summary_file = ($env.GITHUB_STEP_SUMMARY? | default "/dev/null")
        let rows = ($version_warnings | each {|w|
            let path_str = ($w.path | str join ".")
            $"| `($w.host)` | `($path_str)` | `($w.repo):($w.tag)` | `($w.latest)` |"
        } | str join "\n")
        ($"## Pinned images behind upstream\n\n($version_warnings | length) pinned image\(s\) have a newer version on the same tag line. "
            + "Digest refreshes cannot move a pinned tag — run `nu bin/update-oci-digests.nu update <host>.<path> [version]` locally to bump one, or `update-all` for every same-major bump.\n\n"
            + $"| Host | Module path | Pinned | Newest |\n| --- | --- | --- | --- |\n($rows)\n\n")
        | save --append $summary_file
    }

    if ($all_changes | is-empty) {
        print "No digest updates."
        ($"changed=false\ndate=\nfetch_failures=($fetch_failures | length)"
            + $"\nnewer_versions=($version_warnings | length)\n") | save --append $output_file
        exit 0
    }

    let affected_hosts = $all_changes | get host | uniq
    print $"Updated ($all_changes | length) image\(s\) across ($affected_hosts | length) host\(s\)."

    if $dry_run {
        print "DRY_RUN=true — not writing files or validating."
        ($"changed=false\ndate=\nfetch_failures=($fetch_failures | length)"
            + $"\nnewer_versions=($version_warnings | length)\n") | save --append $output_file
        exit 0
    }

    # Validate by evaluating each affected host's toplevel. Catches any
    # eval-time damage from the JSON rewrite (malformed digest, etc.) before
    # the change reaches a PR. A host can fail here for reasons that have
    # nothing to do with this digest bump (e.g. an unrelated pre-existing
    # eval break), so a failure is collected and surfaced in the PR rather
    # than aborting the run — one broken host must not discard every other
    # host's already-rewritten digests.
    print ""
    print "=== Validating affected hosts ==="
    let validation_failures = ($affected_hosts | each { |h|
        print $"  nix eval ($h)"
        let result = (eval-toplevel $h)
        if not $result.ok {
            print $"    FAIL: ($result.stderr)"
            {host: $h, stderr: $result.stderr}
        } else {
            null
        }
    } | compact)

    let date_str = date now | date to-timezone UTC | format date "%Y%m%d"

    $all_changes | to json | save -f $"($report_dir)/oci-changes.json"
    $validation_failures | to json | save -f $"($report_dir)/oci-validation-failures.json"

    ($"changed=true\ndate=($date_str)\nfetch_failures=($fetch_failures | length)"
        + $"\nnewer_versions=($version_warnings | length)\n") | save --append $output_file
}

# Move one pinned entry to a newer tag and refetch its digest in the same
# write. This is the intended way to act on the newer-version warning: the
# digest is what podman actually pulls, so a version edited by hand beside a
# stale digest silently deploys the old image.
def "main update" [
    target: string   # <host>.<module path>, as printed by the warning block
    version?: string # tag to pin; omit to take the newest same-shape upstream tag
]: nothing -> nothing {
    let segments = ($target | split row ".")
    if ($segments | length) < 2 {
        error -e $"Target must be <host>.<path>, e.g. janus.pangolin.images.pangolin \(got '($target)'\)."
        exit 1
    }
    let host = ($segments | first)
    let path = ($segments | skip 1)
    let file = $"nix/hosts/($host)/oci-images.json"
    if not ($file | path exists) {
        error -e $"No oci-images.json for host '($host)' \(expected ($file)\)."
        exit 1
    }

    let manifest = (open $file)
    let specs = (find-image-specs $manifest)
    let matches = ($specs | where path == $path)
    if ($matches | is-empty) {
        let known = ($specs | get path | each {|p| $"($host).($p | str join '.')" } | str join "\n     ")
        error -e $"($target) is not an image entry. Entries on ($host):\n     ($known)"
        exit 1
    }
    let spec = ($matches | first)

    let repo_result = (query-repo $host $path)
    if not $repo_result.ok {
        error -e $repo_result.error
        exit 1
    }
    let repo = $repo_result.repository

    # The rendered tag may carry a GPU suffix the leaf's version does not
    # (mkGpuImage: "release" → "release-openvino"). The suffix belongs to the
    # tag we fetch, never to the version we write back.
    let current_tag = (resolve-tag (rendered-images $host) $repo $spec)
    let suffix = ($current_tag | str substring ($spec.version | str length)..)

    let new_version = if $version != null {
        $version
    } else {
        if not (pinned-tag? $current_tag) {
            error -e $"($target) floats on ($repo):($current_tag); pass a version explicitly to pin it."
            exit 1
        }
        let listing = (list-tags $repo)
        if not $listing.ok {
            error -e $listing.error
            exit 1
        }
        let newer = (newer-than $listing.tags $current_tag)
        if $newer == null {
            print $"($target) is already on the newest ($repo) tag of its shape \(($current_tag)\)."
            exit 0
        }
        $newer.latest | str substring 0..<(($newer.latest | str length) - ($suffix | str length))
    }

    let new_tag = $"($new_version)($suffix)"
    let fetched = (fetch-digest $repo $new_tag)
    if not $fetched.ok {
        error -e $fetched.error
        exit 1
    }

    if ($new_version == $spec.version) and ($fetched.digest == $spec.digest) {
        print $"($target) already pins ($repo):($new_tag) at its current digest; nothing to do."
        exit 0
    }

    print $"($target): ($repo):($current_tag) → ($new_tag)"
    print $"  ($spec.digest | str substring 0..19)… → ($fetched.digest | str substring 0..19)…"

    # Same-shape comparison happily reports a new major, and services get
    # pinned precisely because majors break them — flag it, don't block it.
    if (pinned-tag? $current_tag) and (pinned-tag? $new_tag) {
        let old_major = (tag-nums $current_tag | first)
        let new_major = (tag-nums $new_tag | first)
        if $old_major != $new_major {
            warn $"  Major version change ($old_major) → ($new_major) — check the upstream release notes before deploying."
        }
    }

    if $dry_run {
        print "DRY_RUN=true — not writing files or validating."
        exit 0
    }

    let with_version = (deep-set $manifest ($path ++ ["version"]) $new_version)
    let new_manifest = (deep-set $with_version ($path ++ ["digest"]) $fetched.digest)
    $new_manifest | to json --indent 2 | save -f $file
    print $"Wrote ($file)."

    print $"Validating: nix eval ($host)"
    let result = (eval-toplevel $host)
    if not $result.ok {
        error -e $"($host) no longer evaluates; ($file) is left modified for inspection:"
        print -e $result.stderr
        exit 1
    }
    print "OK — review the diff before committing."
}

# Database images never move in bulk: a major needs a dump and restore, and
# even a same-major tag can change an extension's on-disk format (immich's
# postgres tags carry vectorchord and pgvector versions). Matching on the
# repository's last segment catches ghcr.io/immich-app/postgres too.
def database-repo? [repo: string] {
    ($repo | split row "/" | last) in [postgres pgvector mariadb mysql mongo]
}

# Act on the whole newer-version warning block in one pass. The routine case
# is a run of minor and patch releases where the only edit is the version, so
# every pinned entry moves to the newest tag on its current major. Whatever
# deserves the release notes first — a new major, a database image — is listed
# instead, for `update` to take one at a time.
def "main update-all" [
    ...hosts: string # hosts to cover; every host with an oci-images.json when omitted
    --allow-major    # also take a newer major, except on database images
]: nothing -> nothing {
    let known = (ls nix/hosts/*/oci-images.json | each {|f|
        {host: ($f.name | path dirname | path basename), file: $f.name}
    })
    let unknown = ($hosts | where {|h| $h not-in ($known | get host) })
    if not ($unknown | is-empty) {
        error -e $"No oci-images.json for: ($unknown | str join ', ')"
        exit 1
    }
    let targets = if ($hosts | is-empty) { $known } else { $known | where host in $hosts }

    let pinned = ($targets | each {|h|
        print $"=== Inspecting ($h.host) ==="
        let rendered = (rendered-images $h.host)
        find-image-specs (open $h.file) | par-each {|s|
            let repo = (query-repo $h.host $s.path)
            if not $repo.ok {
                print -e $"  FAIL    ($h.host).($s.path | str join '.'): ($repo.error)"
                null
            } else {
                let tag = (resolve-tag $rendered $repo.repository $s)
                if (pinned-tag? $tag) {
                    {host: $h.host, path: $s.path, version: $s.version, repo: $repo.repository, tag: $tag}
                }
            }
        } | compact
    } | flatten)

    if ($pinned | is-empty) {
        print "No pinned images on the selected hosts."
        exit 0
    }

    let tag_lists = ($pinned
        | get repo
        | uniq
        | par-each {|repo| {repo: $repo, result: (list-tags $repo)} }
        | reduce --fold {} {|it, acc| $acc | upsert $it.repo $it.result })

    let plans = ($pinned | par-each {|p|
        let target = $"($p.host).($p.path | str join '.')"
        let listing = ($tag_lists | get $p.repo)
        let newest = if $listing.ok { newer-than $listing.tags $p.tag }
        if not $listing.ok {
            {kind: "failure", target: $target, detail: $listing.error}
        } else if $newest == null {
            null
        } else if (database-repo? $p.repo) {
            {kind: "held", target: $target, detail: $"($p.repo):($p.tag) → ($newest.latest) \(database image\)"}
        } else {
            let pick = if $allow_major { $newest } else { newer-than $listing.tags $p.tag --same-major }
            if $pick == null {
                {kind: "held", target: $target, detail: $"($p.repo):($p.tag) → ($newest.latest) \(new major\)"}
            } else {
                # As in `update`: a GPU suffix belongs to the fetched tag, never
                # to the version written back.
                let suffix = ($p.tag | str substring ($p.version | str length)..)
                let version = ($pick.latest | str substring 0..<(($pick.latest | str length) - ($suffix | str length)))
                let fetched = (fetch-digest $p.repo $pick.latest)
                if not $fetched.ok {
                    {kind: "failure", target: $target, detail: $fetched.error}
                } else {
                    {
                        kind: "bump"
                        target: $target
                        host: $p.host
                        path: $p.path
                        repo: $p.repo
                        from: $p.tag
                        to: $pick.latest
                        newest: $newest.latest
                        version: $version
                        digest: $fetched.digest
                    }
                }
            }
        }
    } | compact | sort-by target)

    let bumps = ($plans | where kind == "bump")
    let held = ($plans | where kind == "held")
    let failures = ($plans | where kind == "failure")

    print ""
    for b in $bumps {
        print $"  BUMP    ($b.target): ($b.repo):($b.from) → ($b.to)"
        if (tag-nums $b.from | first) != (tag-nums $b.to | first) {
            warn "          major version change — read the upstream release notes before deploying"
        }
        if $b.newest != $b.to {
            print $"          a newer major is out too \(($b.newest)\); left for `update`"
        }
    }

    if not ($held | is-empty) {
        print ""
        warn $"($held | length) pinned image\(s\) left alone — read the release notes, then take each with `update <host>.<path> [version]`:"
        for h in $held {
            print $"     ($h.target): ($h.detail)"
        }
    }

    if not ($failures | is-empty) {
        print ""
        error $"($failures | length) pinned image\(s\) could not be checked:"
        for f in $failures {
            print $"     ($f.target): ($f.detail)"
        }
    }

    print ""
    if ($bumps | is-empty) {
        print "Nothing to bump."
        exit 0
    }
    if $dry_run {
        print "DRY_RUN=true — not writing files or validating."
        exit 0
    }

    let touched = ($bumps | get host | uniq)
    for host in $touched {
        let file = ($targets | where host == $host | first | get file)
        let updated = ($bumps | where host == $host | reduce --fold (open $file) {|b, m|
            deep-set (deep-set $m ($b.path ++ ["version"]) $b.version) ($b.path ++ ["digest"]) $b.digest
        })
        $updated | to json --indent 2 | save -f $file
    }

    print "=== Validating touched hosts ==="
    let broken = ($touched | each {|h|
        print $"  nix eval ($h)"
        let result = (eval-toplevel $h)
        if not $result.ok {
            print -e $result.stderr
            $h
        }
    } | compact)
    if not ($broken | is-empty) {
        error -e $"($broken | str join ', ') no longer evaluate; their oci-images.json files are left modified for inspection."
        exit 1
    }
    print $"Bumped ($bumps | length) image\(s\) across ($touched | length) host\(s\) — review the diff before committing."
}

def warn [--error, message: string]: nothing -> nothing {
  message-with-color $error yellow $message
}

def error [--error (-e), message: string]: nothing -> nothing {
  message-with-color $error red $message
}

def message-with-color [error: bool, color: string, message: string]: nothing -> nothing {
  if $error {
    print -e $"(ansi $color)($message)(ansi reset)"
  } else {
    print $"(ansi $color)($message)(ansi reset)"
  }
}
