---
name: bump-oci-images
description: Use this skill when updating the pinned container image digests in `nix/hosts/*/oci-images.json` — "bump the images on atlas", "update <service>'s container", "why is this service still on the old image", or reviewing the PR the weekly digest-refresh CI opened. Covers the local refresh script, how to read the resulting diff, and the deploy-time consequences of a digest change. Not for adding a new service — use draft-oci-service for that.
---

# Bumping OCI image digests

## The routine case is already automated

`.github/workflows/oci-update.yml` runs weekly (Sundays 04:00 UTC), refreshes every digest,
commits to a branch, and opens a PR. It also accepts a `dry_run` input for manual dispatch.

So before doing anything: **is the user asking for something CI doesn't already do?** Legitimate
reasons to be here are an urgent single-service bump, a digest that needs to move now rather than
Sunday, reviewing the PR CI produced, or debugging why a bump didn't take effect. If the ask is
just "keep images current", the answer is that it already happens — say so.

## The script does the whole job

`bin/update-oci-digests.nu` walks each host's `oci-images.json`, finds every leaf
record with both `version` and `digest`, resolves that entry's repository via `nix eval` against
the host config, fetches the live digest with `skopeo inspect`, rewrites the JSON in place, and
then validates by evaluating each affected host's toplevel.

It needs `skopeo`, which is in the dev shell but not necessarily on your PATH — run it under
`nix shell nixpkgs#skopeo` if it isn't.

```nu
# every host
nu bin/update-oci-digests.nu

# one or more hosts (janus hecate atlas pallas vulcan)
nu bin/update-oci-digests.nu atlas

# see what would change without writing anything
with-env {DRY_RUN: "true"} { nu bin/update-oci-digests.nu atlas }
```

Reports (`oci-changes.json`, `oci-fetch-failures.json`, `oci-validation-failures.json`,
`oci-version-warnings.json`) go to `/tmp` unless `OCI_REPORT_DIR` says otherwise, deliberately
keeping them out of the working tree you are about to review.

It deliberately does not touch git — it leaves modified files in the working tree for review.
Do not reimplement any part of this inline. If it fails, fix the script.

Two things it already handles, so don't "fix" them again: it points
`CONTAINERS_REGISTRIES_CONF` at a minimal v2 file because skopeo ≥1.23 refuses to parse the legacy
v1 `registries.conf` that the NixOS containers module still emits, and it quotes each path segment
so dashed attribute names (`forgejo-runner`, `calibre-web-auto`) evaluate.

## Reading the diff

For each changed entry, ask whether that service *should* be on a floating tag at all.

- **Floating tag (`latest`) is fine** for services with a stable API surface where an unexpected
  version jump is recoverable.
- **Pin an explicit semver** for services that break on major bumps — Pi-hole is the standing
  example. A floating tag on one of those turns a routine digest refresh into an outage.

If a diff shows a service moving several major versions at once, that is the signal it should have
been pinned, not a reason to merge faster.

## Pinned entries: the warning block, not the diff

A pinned tag's digest does not move, so a pin **never appears in the diff**. The script instead
scans the registry's tag list for a newer release on the same tag line and reports it separately —
as a `!! N pinned image(s) have a newer upstream version` block in the log, a table in the PR body,
and a job summary section (the summary is written even in weeks that open no PR, since a stale pin
produces no diff to hang one on).

Acting on a warning is the `update` subcommand. It takes the exact target the warning line prints
and rewrites `version` and `digest` together, then evaluates the host's toplevel:

```nu
# move to the newest tag of the same shape — the one the warning named
nu bin/update-oci-digests.nu update janus.pangolin.images.pangolin

# pin an explicit tag instead (also how a floating tag gets pinned)
nu bin/update-oci-digests.nu update janus.pangolin.images.pangolin 1.22.2
```

It honors `DRY_RUN`. A floating tag with no version given is refused rather than guessed, and a
change of major version is flagged but not blocked. **Never edit `version` by hand without
re-running** — the digest is what podman actually pulls, so a bumped version beside a stale digest
silently deploys the old image.

When the warning block is a run of minor and patch releases, take them all at once with `update-all`. It moves every pinned entry to the newest tag on its current major, writes each touched host once, then evaluates those hosts. Database images (`postgres`, `mariadb`, `mysql`, `mongo`, matched on the repository's last segment) and new majors are never taken; they are listed at the end with their targets, for `update` once the release notes have been read. `--allow-major` lifts the major restriction but never the database one. Like `update`, it honors `DRY_RUN`.

```nu
# every host, or name some
nu bin/update-oci-digests.nu update-all
nu bin/update-oci-digests.nu update-all atlas janus
```

A same-major bump is still a release: skim the `BUMP` lines before deploying. Traefik bundled with Pangolin is the standing exception to "same major is safe": take a Traefik minor only once the Pangolin release in use ships with it.

Comparison is by tag *shape*: digit runs are normalized to `#` and only tags of the same shape are
compared. That is why `17.2-alpine` is never measured against `17.2-alpine3.16` (a different
variant) and why recyclarr's bare `8` pin is measured against `9` rather than `8.4.1` (tag `8`
already floats onto 8.4.1). It errs toward silence: an upstream that renames part of a tag changes
its shape and drops out of comparison, so absence of a warning is not proof a pin is current.

Warnings are advisory and never block. A registry that refuses a tag listing is skipped, and a
newer major on a service that was pinned *because* it breaks on major bumps is information, not an
instruction — check the upstream release notes before taking it.

## After the bump: what a digest change actually costs

A digest change means the container gets recreated on the next deploy, which drags in every
consequence of that service restarting.

- **Pi-hole hosts (pallas, hecate) are the dangerous case.** Recreating Pi-hole drops LAN DNS
  inside deploy-rs's 30-second confirmation window, and a good activation gets rolled back. Deploy
  by IP with `--confirm-timeout 120`. See the `deploy-host` skill — do not deploy a Pi-hole digest
  bump without reading it.
- **Registry pulls need working DNS on the target host.** This is what made the Pi-hole bump
  deadlock: stopping the container left the host with no resolver, so the pull died with
  "no such host" mid-activation. Before and after, check that the host's `/etc/resolv.conf`
  lists 127.0.0.1, 1.1.1.1 and 1.0.0.1 with no 100.x netbird address (the `deploy-host`
  skill has the command).
- **A sops-rendered environment file does not reload on its own.** If the bump coincides with a
  changed secret, the recreated container picks up the new file, but a secret changed *without* a
  digest change does not — restart `podman-<service>` explicitly.

## Verifying it took

```nu
# the digest the host is actually running
ssh <host> 'podman inspect <container> | get 0.ImageDigest'
```

Compare against `oci-images.json`. A mismatch means the container was never recreated — the deploy
updated the spec without restarting the unit.

Remote commands run in nushell, and `podman inspect` output is structured — use `get`, not `jq`
pipelines, and `first`/`last` rather than `head`/`tail`.
