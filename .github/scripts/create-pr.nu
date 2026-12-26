#!/usr/bin/env nu

# Open — or refresh — the PR for the already-pushed flake-update branch, using
# the merged build-report.json produced by merge-reports.nu. The prepare job is
# responsible for committing and pushing the branch; this script only calls
# the GitHub API, then closes the older bump PRs the new one supersedes.

use build-failures.nu [render-failure]

# GitHub rejects a PR body over 65536 characters, which would leave the pushed
# branch without a PR. Past this many, failures are listed without their logs.
const max_failure_logs = 40000

# Hosts share most of their closure, so one broken package tends to fail on
# several of them: list each once, with the hosts it breaks.
def failures-section [build_results: list<any>]: nothing -> string {
    let failures = ($build_results
        | each {|b| $b.failures | insert host $b.host }
        | flatten)

    if ($failures | is-empty) { return "No build failures." }

    $failures
    | uniq-by key
    | reduce --fold { size: 0, parts: [] } {|f, acc|
        let hosts = ($failures | where key == $f.key | get host | str join ", ")
        let full = (render-failure $f $" on ($hosts)")
        let size = $acc.size + ($full | str length)
        if $size <= $max_failure_logs {
            { size: $size, parts: ($acc.parts | append $full) }
        } else {
            { size: $acc.size, parts: ($acc.parts | append $"**($f.name)** on ($hosts): see the job log") }
        }
    }
    | get parts
    | str join "\n\n"
}

def main [branch_name: string, date_str: string] {
    let report = open build-report.json

    # Input changes table
    let inputs_section = if ($report.input_changes | is-empty) {
        "No inputs changed."
    } else {
        let rows = ($report.input_changes | each {|c|
            $"| ($c.input) | `($c.before_rev)` \(($c.before_date)\) | `($c.after_rev)` \(($c.after_date)\) |"
        } | str join "\n")
        $"| Input | Before | After |\n| --- | --- | --- |\n($rows)"
    }

    # Build results table
    let build_rows = ($report.build_results | each {|b|
        let icon = if $b.status == "success" { "✅" } else { "❌" }
        let elapsed = ($b.elapsed | into duration --unit sec)
        $"| ($icon) ($b.host) | ($b.status) | ($elapsed) |"
    } | str join "\n")

    let builds_section = $"| Host | Status | Time |\n| --- | --- | --- |\n($build_rows)"

    # The same warning fires once per host, so dedupe and attribute instead
    # of listing seven copies of one nixpkgs deprecation.
    let warning_pairs = ($report.build_results
        | each {|b| $b.warnings? | default [] | each {|w| { host: $b.host, warning: $w } } }
        | flatten)

    let warnings_section = if ($warning_pairs | is-empty) {
        "No evaluation warnings."
    } else {
        let host_count = ($report.build_results | length)
        ($warning_pairs | get warning | uniq | each {|w|
            let hosts = ($warning_pairs | where warning == $w | get host)
            let attribution = if ($hosts | length) == $host_count {
                "all hosts"
            } else {
                $hosts | str join ", "
            }
            # Four-backtick fence for the same reason as in render-failure.
            $"**($attribution)**\n\n````\n($w)\n````"
        } | str join "\n\n")
    }

    let pr_body = $"## Updated Flake Inputs

($inputs_section)

## Build Results

($builds_section)

## Build Failures

(failures-section $report.build_results)

## Evaluation Warnings

($warnings_section)
"

    let api_base = $env.GITHUB_API_URL
    let repo = $env.GITHUB_REPOSITORY
    let owner = $env.GITHUB_REPOSITORY_OWNER
    let headers = {
        Authorization: $"Bearer ($env.GITHUB_TOKEN)"
        Accept: "application/vnd.github+json"
        "X-GitHub-Api-Version": "2022-11-28"
    }

    # Every call uses --allow-errors --full so a non-2xx arrives as data to
    # classify instead of aborting the job mid-flight, which would leave the
    # pushed branch with no PR pointing at it.
    #
    # The branch is date-stamped, so a second run on the same day (the daily
    # schedule plus a manual dispatch) reuses one that already has an open PR;
    # POSTing again is a 422. Update that PR instead so its tables reflect the
    # newest build.
    let existing = (http get --full --allow-errors --headers $headers
        $"($api_base)/repos/($repo)/pulls?head=($owner):($branch_name)&state=open")

    if $existing.status != 200 {
        print --stderr $"ERROR: could not list open PRs for ($branch_name) \(status ($existing.status)\): ($existing.body | to json -r)"
        exit 1
    }

    let pr = if ($existing.body | is-not-empty) {
        let number = ($existing.body | first | get number)
        let response = (http patch
            --full
            --allow-errors
            --content-type "application/json"
            --headers $headers
            $"($api_base)/repos/($repo)/pulls/($number)"
            { title: $"Flake bump ($date_str)", body: $pr_body })

        if $response.status != 200 {
            print --stderr $"ERROR: failed to update PR #($number) \(status ($response.status)\): ($response.body | to json -r)"
            exit 1
        }

        print $"PR updated: ($response.body.html_url)"
        $response.body
    } else {
        let response = (http post
            --full
            --allow-errors
            --content-type "application/json"
            --headers $headers
            $"($api_base)/repos/($repo)/pulls"
            {
                title: $"Flake bump ($date_str)"
                body: $pr_body
                head: $branch_name
                base: "main"
            })

        if $response.status != 201 {
            print --stderr $"ERROR: failed to create PR for ($branch_name) \(status ($response.status)\): ($response.body | to json -r)"
            exit 1
        }

        print $"PR created: ($response.body.html_url)"
        $response.body
    }

    close-superseded $pr $branch_name $api_base $repo $headers
}

# Close every other open bump PR, now that this one is live. Each lock bump
# starts from main, so an older one is a strict subset of the newest and only
# invites merging a stale lock — or, merged second, rolling nixpkgs back.
#
# Runs only after the new PR exists, so a failed run never leaves zero bump
# PRs open. Matching on the bot author as well as the branch prefix keeps a
# hand-opened flake-update-* branch out of reach.
def close-superseded [pr: record, branch_name: string, api_base: string, repo: string, headers: record] {
    let listed = (http get --full --allow-errors --headers $headers
        $"($api_base)/repos/($repo)/pulls?state=open&base=main&per_page=100")

    if $listed.status != 200 {
        print --stderr $"ERROR: could not list open PRs to close superseded bumps \(status ($listed.status)\): ($listed.body | to json -r)"
        exit 1
    }

    let stale = ($listed.body | where {|p| (
        ($p.head.ref | str starts-with "flake-update-")
            and $p.head.ref != $branch_name
            and $p.head.repo?.full_name? == $repo
            and $p.user.login == "github-actions[bot]"
    ) })

    if ($stale | is-empty) {
        print "No superseded flake bump PRs open."
        return
    }

    # Attempt every PR before failing, so one bad call doesn't leave the rest
    # open; the red job is the signal to tidy whatever is left by hand.
    let failures = ($stale | each {|old|
        let commented = (http post --full --allow-errors
            --content-type "application/json"
            --headers $headers
            $"($api_base)/repos/($repo)/issues/($old.number)/comments"
            { body: $"Superseded by #($pr.number)." })

        let closed = (http patch --full --allow-errors
            --content-type "application/json"
            --headers $headers
            $"($api_base)/repos/($repo)/pulls/($old.number)"
            { state: "closed" })

        if $closed.status != 200 {
            print --stderr $"ERROR: failed to close PR #($old.number) \(status ($closed.status)\): ($closed.body | to json -r)"
            return $old.number
        }

        # The closed PR keeps a "Restore branch" button, so deleting the head
        # loses nothing while keeping dated branches from piling up. 422 means
        # it is already gone.
        let deleted = (http delete --full --allow-errors --headers $headers
            $"($api_base)/repos/($repo)/git/refs/heads/($old.head.ref)")

        if $deleted.status not-in [204 422] {
            print --stderr $"WARNING: closed PR #($old.number) but could not delete ($old.head.ref) \(status ($deleted.status)\)"
        }

        if $commented.status != 201 {
            print --stderr $"WARNING: closed PR #($old.number) without its superseded-by comment \(status ($commented.status)\)"
        }

        print $"Closed superseded PR #($old.number) \(($old.head.ref)\)"
        null
    } | compact)

    if ($failures | is-not-empty) {
        exit 1
    }
}
