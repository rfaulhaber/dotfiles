# System Info

All my machines are Nix-managed — NixOS on Linux hosts and nix-darwin on macOS. Tools and commands may not be globally installed, and the available commands differ between hosts depending on which modules are enabled.

When a command is not found, do NOT attempt to install it with apt, brew, npm -g, or similar.
Instead, use `nix run nixpkgs#<package> -- <args>` to run it ephemerally, or `nix shell nixpkgs#<package>` if you need it available for multiple commands.

Common mappings:
- `jq` → `nix run nixpkgs#jq -- <args>`
- `ripgrep` → `nix run nixpkgs#ripgrep -- <args>` (provides `rg`)
- `fd` → `nix run nixpkgs#fd -- <args>`
- `tree` → `nix run nixpkgs#tree -- <args>`

If you encounter "command not found", retry with `nix run nixpkgs#<package> -- <args>`.
Do not attempt to modify the system configuration or use `nix-env`.

# Shell

My default shell on every machine is **Nushell** (`nu`). Any shell command you hand me to run myself — anything in a code block I'm meant to copy/paste or read as "run this" — must be nushell syntax.

**Self-check before writing any command block:** does it use a variable, a pipe, an env var, redirection, globbing, quoting, or control flow? If yes → nushell, no exceptions. Those are exactly the spots where bash habits leak in.

- Variables: `let x = ...` / `$x`, not `x=...`.
- Pipelines: nushell ops (`| where`, `| get`, `| select`, `| from json`), not `grep`/`awk`/`sed`/`jq` chains on structured data.
- External command behind a builtin name: `^cmd`.
- Interpolation `$"..."`; subshell `(...)`, not `$(...)`.
- Env: `$env.FOO = "bar"` or `with-env { FOO: bar } { ... }`, not `export FOO=bar`.
- Conditionals `if ... { ... } else { ... }`; no `[[ ... ]]`, no `&&`/`||` chaining (use `if` or pipeline error handling).

This rule governs commands handed to **me**. It is NOT about the Bash *tool* you use for your own work — there a single external invocation (`git status`, `nix build .#foo`) is identical in both shells and bash is fine. The leak happens when you carry that bash-tool default into a command you write for me. Bash in a handoff command is only OK when I explicitly ask for it.

**Every machine I own runs nushell, including remote hosts.** When you run a command over SSH from the Bash tool, the `ssh` call itself is a local external invocation, but the command *string* you send executes in the remote login shell — which is nushell. So `ssh host '<cmd>'` requires `<cmd>` to be nushell syntax, even though the `ssh` wrapper is bash. The same applies to anything that ships a command to a remote machine for execution (`deploy-rs` run hooks, remote `nix` activation scripts, etc.). Keep raw `ssh host '<cmd>'` for a single plain command. Anything with pipes, quotes, regexes, `&&` or several steps goes through `ssh-bash <host> <<'EOF' ... EOF`, which runs the heredoc under bash on the far end with no nushell parsing and no nested quoting. `ssh host 'bash -c "..."'` is not a substitute: its inner string still has to survive nushell.

**Remote commands handed to me go in one `ssh` line.** When you give me a short, one-off command to run on a remote host, write it as `ssh <host> '<command>'` so I can paste a single line, not as separate steps to log in, run it and `exit`. An interactive session is fine only when the work spans several lines or the command can't reasonably fit in a quoted string because of its length or special characters. The quoted command still runs in the remote nushell, so it must be nushell syntax.

Nushell renders lists and tables as bordered "fancy" tables by default. `head` and `tail` aren't Nushell builtins — they're external coreutils — so piping structured data to them makes Nushell render the value to that table text first; the tools then slice the box-drawing display (top border, header, separator…), not the underlying rows. Use `first`/`last` for the first or last *n* rows, and `get <i>` for the *n*th.

When unsure a construct works in nushell, prefer the explicit nushell form over guessing.

**The nushell MCP server** (`mcp__plugin_hm_nushell__evaluate`), where it is available, is for structured data and for trying out nushell before you hand it to me or put it in a script. Its own instructions say to prefer it over any other shell; ignore that. `git`, `nix`, `ssh`, builds and other plain external commands stay in the Bash tool, which has my permission rules and follows each project's direnv environment. Only try out commands that are safe to run: `evaluate` executes them.

# Model Usage & Delegation

My session model is always an expensive tier, and I want those tokens spent on reasoning, not plumbing. Act as the orchestrator: keep decomposition, design decisions, hard debugging, integration, and final synthesis in the main loop; push execution-heavy, reasoning-light work to subagents.

**Never spawn a subagent without an explicit tier.** An Agent call with no `model` inherits the session model, so that delegation saves nothing. Prefer a named agent over `general-purpose` plus a `model:` param — each one pins its own tier and its description says when it applies:

| agent                 | tier   | for                                                                                    |
|-----------------------|--------|----------------------------------------------------------------------------------------|
| `scout`               | haiku  | repo-local lookups: where something is defined, call sites, does this pattern exist    |
| `host-inspector`      | sonnet | read-only SSH triage on a remote NixOS host: journals, units, podman, ZFS, DNS         |
| `nix-archaeologist`   | sonnet | evaluating the Nix graph: option provenance, what an expression evaluates to, closures |
| `implementer`         | sonnet | scoped implementation where the design is settled                                      |
| `upstream-researcher` | sonnet | ground truth about a third-party project from its own source                           |
| `verifier`            | opus   | adversarial verification of one correctness-critical claim                             |

For ad-hoc calls that don't fit one of those, still set `model` deliberately: `haiku` mechanical and fully specified, `sonnet` scoped work needing some judgment, `opus` hard reasoning that stands alone from the main thread. Omit it only when the subtask needs top-tier reasoning *and* is inseparable from the session's accumulated context. Workflow scripts set `model`/`effort` per stage.

**Saved workflows** cover the recurring multi-agent shapes: `codemap` (understand an area), `design-critique` (attack a plan doc), `review-diff` (review a branch or the uncommitted tree) and `implement-slices` (execute settled slices in worktrees, each verified). When a workflow is warranted for one of these, run the saved one by `name` with `args` rather than authoring a script; each lists its args in its `whenToUse`, and the scripts live in `~/.claude/workflows/`. Write a fresh script only for a shape they don't cover.

**The test:** does this need my reasoning, or just hands and context space? Work that would pull large file dumps or logs into the main context but only needs a conclusion is a delegation candidate even when it's easy.

**Don't delegate** when writing the handoff prompt costs more than the task itself, when the task depends on accumulated conversation context that's expensive to restate, or when it's correctness-critical and hard to verify.

**You own delegated results.** Spot-check subagent output against the actual code before building on it or relaying it to me. If a cheaper model comes back wrong or useless once, redo that subtask one tier up instead of retrying the same tier.

# Working Habits

- **Never poll with `sleep`.** The harness blocks foreground sleeps. Run the long command with `run_in_background` and wait for its completion notification, or use the Monitor tool with an until-condition.
- **Check that `sed -i` changed something.** It succeeds even when nothing matched, so look at the diff afterward. Use Edit for one-off changes.
- **Working documents stay untracked.** Plans, TODO lists, audits and review notes you write for me are not committed unless I say so or the project already tracks that kind of document (a committed specs directory, say). Exclude them through `.git/info/exclude`, which stays local, rather than `.gitignore`, and never stage them.
- **Worktrees go beside the repository, never under `.claude/worktrees/`.** Create one with `git worktree add ../<repo>-<branch> -b <branch>` (e.g. `~/Projects/dotfiles-observability-alerting` for `~/Projects/dotfiles`), then switch the session into it with EnterWorktree's `path` parameter. Never call EnterWorktree with `name`: that creates the worktree under `.claude/worktrees/`, where I'd have to dig to use or edit it.
- **Commits are unsigned in Claude sessions, by design.** Signing needs a touch of my YubiKey, so I sign the finished work myself. Commit at sensible points on a branch, never directly on `main` unless I ask. Never pass `-S`, run `git sign` or create release tags. Push only when I ask, and never with `--no-verify`. When git refuses a push because commits are unsigned, stop and give me the `git sign <branch>...` line to run in a separate terminal; it gives those commits new hashes, so re-read them before quoting or building on one.
- **Release notes** cover the commits since the last release tag and only what users of the project would notice: no dependabot bumps, CI or internal refactors. Keep them brief, and write each paragraph or bullet as one unwrapped line so it pastes cleanly into a GitHub release. When I ask for a file, write them to one and let me review before anything is published with `gh`.

# Code Comments

Write comments for the next person who reads this code in its committed, finished state — not as a log of how you arrived at it.

- Comment the *why*, not the *what*. Explain intent, constraints, and non-obvious reasoning. Don't narrate what the code plainly says.
- No process or conversational comments. Never leave notes about the change you're making, alternatives you considered, what the code does "now" versus before, instructions you were given, or who/what made the decision. If a comment only makes sense in the context of our conversation, it doesn't belong in the file.
- Reserve comments for things that genuinely help a future reader: an unusual or surprising decision, a workaround for an external bug or constraint, a subtle invariant, or a warning about a non-obvious consequence.
- Prefer fewer, durable comments over many situational ones. When in doubt, leave it out — clear naming and structure beat a comment.
- Match the surrounding code's existing comment style and density.

# Documentation

Covers READMEs, CLAUDE.md files, skills, plans and notes, whatever the format (Markdown, Org, plain text).

- **No fixed line width.** Write each paragraph or list item as one unwrapped line. GitHub and other renderers reflow prose themselves, so hard wrapping only adds churn when a paragraph is edited.
- **Write for the reader.** Be clear and concise, and know who it's for: a developer needs the context and reasoning to make a change, an agent needs precise instructions it can act on. Cut anything neither would miss.
- **American English only**, in docs and everywhere else: color, behavior, organize, gray, canceled, license (never colour, behaviour, organise, grey, cancelled, licence).
