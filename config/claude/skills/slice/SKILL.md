---
name: slice
description: Use when asked to find, pick or start the next piece of planned work in a repository — "find the next slice", "what's next", "next item on the plan", "pick up where we left off", "work the next issue", "begin #123" — where the work is tracked in GitHub issues or a plan on disk (a plan doc, a TODO list, an org file, a phased spec). Also use when asked how the next slice is chosen in a project.
---

# Next slice

A slice is the smallest set of ready plan items that lands coherently as one reviewable branch. This skill finds it from the project's own plan, states the pick, and (unless the user only asked what's next) carries it to a reviewed, uncommitted branch.

## 0. Project rules

Read `.claude/slice.md` at the repository root if it exists. It holds what this skill cannot know: where the plan lives, which source wins, the ordering, gates and parked work, and the steps after the pick (critique lenses, test gates, hand-off). Wherever it disagrees with this file, it wins. Also follow anything the project's `CLAUDE.md`, `AGENTS.md` or a tasking doc they point to says about choosing work, and any memory recording a current priority, gate or freeze.

## 1. Find the plan

If the user named items ("begin #123", "the auth phase"), take those and go to step 3.

Otherwise locate the sources, in this order, stopping once the project rules or pointers name them:

1. The sources `.claude/slice.md`, `CLAUDE.md` or memory name.
2. GitHub issues, when the remote is on GitHub and the repo has open issues: `gh issue list --state open --json number,title,labels,milestone`, and milestones with `gh api repos/{owner}/{repo}/milestones`.
3. Plans on disk: `docs/**/plans/`, `docs/**/specs/`, `notes/`, `PLAN*.md`, `TODO*`, `ROADMAP*`, `*.org` files with TODO keywords, `overnight-plan.toml`. A plan has unchecked items (`- [ ]`, org `TODO`/`NEXT`), numbered phases or steps, or a status column.

When two sources disagree and nothing says which wins, ask. When there is no plan at all, say so and stop; do not invent work from code TODOs or your own ideas.

## 2. Pick

**Order.** Follow the plan's own order: phase or milestone by the number in its title (GitHub's milestone id is creation order, not plan order), then priority labels or markers, then the smaller scope. Skip anything marked parked, deferred or on hold.

**Ready.** An item is ready when:

- every blocker or earlier prerequisite it depends on is done,
- nothing marks it as owned elsewhere: `status:in-progress`, `waiting`, `on-hold`, `needs-decision`, `kind:decision` or the project's equivalents,
- no open PR, branch or worktree already carries it (`gh pr list`, `git branch -a`, `git worktree list`), and it does not build on code that one of those carries,
- it is not already done at HEAD. Plans on disk lag the code: check `git log` and the code itself for each candidate before trusting an unchecked box.

**Existing branches.** A branch, worktree or PR that carries a plan item, however little it holds, may be another session's work in progress or an earlier slice waiting to land. When one carries the next item in order, stop and ask: name the branch, what it holds and when it last moved, and recommend resuming it, landing it, or setting it aside.

Read each candidate in full (`gh issue view N` with its comments and blocked-by list, or the plan section), not only its title.

**Shape.** Take the smallest set of ready items that belong in one branch: items sharing a code path, a defect with the hardening its fix needs, an item with the test support it requires. An item too large for one reviewable branch (an `XL` scope, a multi-day phase) gets a proposed split instead of being taken whole.

**Don't fall through.** When the next item in order is blocked only on the user (a decision, credentials, an account, a setting, hardware), stop and ask before picking from later in the plan. Give one short list: each blocked item, the exact answer or setup it needs, and your recommendation, so most answers are one word. Move past it only when the user says so, or when the block is external and nobody can act on it now.

## 3. State the pick

In two or three sentences: the items (numbers or plan headings), why these and why now, what you skipped ahead of them and why, and the done-when (the acceptance criteria, or your reading of them when the plan has none). Then carry on without asking for confirmation, unless candidates are genuinely tied or the work needs a decision the plan does not record.

If the user only asked what is next, stop here.

## 4. Do the work

Follow the project's post-pick steps from `.claude/slice.md` when it has them. Otherwise, scaled to the slice:

1. Branch from the default branch, or a worktree beside the repo when another session shares the checkout.
2. For anything beyond a small, obvious change: a short design in the scratchpad that lists the facts it relies on, critiqued with the saved `design-critique` workflow before touching source. Findings that would widen scope become follow-up items, not part of this slice.
3. Implement, with tests that fail before the change and pass after it. Run the project's own gates.
4. For anything beyond a small change: the saved `review-diff` workflow on the branch, with the design as `spec`. Fix confirmed findings, judge contested ones yourself, re-run the gates.

## 5. Hand off

Report the slice, what changed, the gates and their results, the review outcome, and the follow-ups to file. Name which plan items this closes (issues to close, boxes to tick) but leave them alone. Leave the work uncommitted on the branch.

## Project rules file

`.claude/slice.md` is free-form prose for the agent. Give it what a newcomer to the project would get wrong:

```markdown
# Slicing rules

- Source: GitHub issues on owner/repo win over every doc. Milestones are phases P0..P16 in title order.
- Skip milestones whose title says Parked, and issues labeled status:waiting or kind:decision.
- Until #488 closes, pick only from the no-regret list in docs/specs/rescope.md §6; if none is ready, ask.
- Design critique lenses: transactions, tenancy-security, migration-tests-ui.
- Gates: `cargo test --workspace`, then cargo-mutants on the diff; record test counts before and after.
- Hand-off ends uncommitted; the user lands it with /land.
```
