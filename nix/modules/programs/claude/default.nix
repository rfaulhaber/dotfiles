{
  config,
  lib,
  pkgs,
  inputs,
  isLinux,
  ...
}:
with lib;
let
  cfg = config.modules.programs.claude;
  mcp = config.modules.programs.mcp;
in {
  options.modules.programs.claude = {
    enable = mkEnableOption false;

    allowedTools = mkOption {
      type = types.listOf types.str;
      default = [
        # Deliberately absent, despite being the two highest-frequency prompts:
        # `ssh` and `ssh-bash` (a blanket allow authorizes any remote command,
        # including deploy-rs and nixos-rebuild switch) and `python3`
        # (arbitrary code). The prompt is the only thing gating those. `cargo`
        # and `nix develop` stay out for the same reason: `cargo run`, build
        # scripts and `nix develop -c` all execute arbitrary code.

        # Nix — evaluation, build, and query only. Nothing that activates a
        # system generation, and nothing that mutates the store.
        "Bash(nix eval*)"
        "Bash(nix build*)"
        "Bash(nix fmt*)"
        "Bash(nix flake check*)"
        "Bash(nix flake metadata*)"
        "Bash(nix flake show*)"
        "Bash(nix why-depends*)"
        "Bash(nix path-info*)"
        "Bash(nix derivation show*)"
        "Bash(nix-instantiate*)"
        "Bash(nix-store -q*)"

        # Git. `git add` only stages, and flake evaluation cannot see untracked
        # files, so it is a prerequisite for most nix work here rather than a
        # write. Note these are prefix globs: `git -C <dir> status` matches none
        # of them and still prompts.
        "Bash(git status*)"
        "Bash(git log*)"
        "Bash(git diff*)"
        "Bash(git branch*)"
        "Bash(git show*)"
        "Bash(git rev-parse*)"
        "Bash(git ls-files*)"
        "Bash(git add*)"

        # Read-only commands
        "Bash(find *)"
        "Bash(grep *)"
        "Bash(rg *)"
        "Bash(sed -n*)"
        "Bash(wc *)"
        "Bash(ls *)"
        "Bash(man *)"
        "Bash(which *)"
        "Bash(journalctl*)"
        "Bash(systemctl status*)"
        "Bash(systemctl cat*)"
        "Bash(nix run nixpkgs#ripgrep *)"
        "Bash(nix run nixpkgs#jq *)"
        "Bash(nix run nixpkgs#fd *)"
        "Bash(nix run nixpkgs#tree *)"
        "Bash(nix run nixpkgs#bat *)"
        "Bash(nix run nixpkgs#yq *)"
        "Bash(nix run nixpkgs#eza *)"
        "Bash(nix run nixpkgs#dasel *)"
        "Bash(nix run nixpkgs#gron *)"
        "Bash(nix run nixpkgs#glow *)"
        "Bash(nix run nixpkgs#htop *)"
        "Bash(nix run nixpkgs#btop *)"
        "Read"
        "WebFetch(domain:crates.io)"
        "WebFetch(domain:docs.rs)"
        "WebFetch(domain:github.com)"
        "WebFetch(domain:api.github.com)"
        "WebFetch(domain:raw.githubusercontent.com)"
        "WebFetch(domain:nixos.wiki)"
        "WebFetch(domain:search.nixos.org)"
        "WebSearch"
      ];
      description = ''
        Tool patterns to allow without prompting.
        Uses glob syntax: Bash(command *) matches any bash call starting with "command".
        Setting this in a host config replaces the defaults. To extend them, use:
          modules.programs.claude.allowedTools = lib.mkAfter [ "Bash(npm *)" ];
        The `Bash(...)` entries also drive crush's bash permission hook and
        opencode's `permission.bash` rules when the respective
        `reuseClaudeConfig` option is on.
      '';
    };

    deniedTools = mkOption {
      type = types.listOf types.str;
      default = [
        # The global pre-push hook refuses unsigned commits. These are the ways
        # around it: the flag that skips hooks, jj, which never runs them, and
        # the GitHub tools that commit through the API without git.
        "Bash(git push*--no-verify*)"
        "Bash(git -C * push*--no-verify*)"
        "Bash(jj git push*)"
        # `Bash(...)` rules never see the nushell MCP server's shell.
        "mcp__plugin_hm_nushell__evaluate(input:*git*push*--no-verify*)"
        "mcp__plugin_hm_nushell__evaluate(input:*jj git push*)"
        "mcp__plugin_hm_github__push_files"
        "mcp__plugin_hm_github__create_or_update_file"
        "mcp__plugin_hm_github__delete_file"
      ];
      description = "Tool patterns to always deny.";
    };

    memoryRoot = mkOption {
      type = types.nullOr types.str;
      default = null;
      example = "~/.claude-memory";
      description = ''
        Directory, synced between machines (Syncthing, say), holding one auto
        memory directory per repository. Claude Code's default location,
        `~/.claude/projects/<project>/memory`, is named after the checkout's
        absolute path, so the same repo at different paths on two machines gets
        unrelated memory. Setting this installs `claude-memory`, which opts the
        current checkout in by writing `autoMemoryDirectory = <root>/<repo>` to
        its `.claude/settings.local.json` and seeding that directory from the
        default one. Repositories that are not opted in keep the default. The
        user-level `autoMemoryDirectory` is deliberately left unset: Claude Code
        uses it as one flat directory shared by every repository. Must be
        absolute or start with `~/`; a Nix path literal would copy the
        directory into the store.
      '';
    };
  };

  config = let
    # Every field here is optional and its shape varies between releases, so
    # each accessor tolerates the key being absent, null, or the wrong type —
    # a statusline that errors renders as a bare error string on every frame.
    # rate_limits only appears on subscription auth, and only after the first
    # API response of the session.
    statusLineProgram = pkgs.writeText "claude-statusline.jq" ''
      def sstr: select(type == "string" and . != "");
      def tilde:
        (env.HOME // "") as $h
        | if ($h != "" and startswith($h)) then "~" + .[($h | length):] else . end;

      def model_name: if (.model | type) == "object" then .model.display_name else .model end;
      def style_name: if (.output_style | type) == "object" then .output_style.name else .output_style end;
      def work_dir:   (if (.workspace | type) == "object" then .workspace.current_dir else null end) // .cwd;
      def cost_usd:
        if (.cost | type) == "object" then .cost.total_cost_usd
        elif (.session | type) == "object" then .session.total_cost_usd
        else null end;
      def effort_level: if (.effort | type) == "object" then .effort.level else null end;
      def context_pct:
        if (.context_window | type) == "object" then .context_window.used_percentage else null end;
      def session_pct:
        if (.rate_limits | type) == "object" and (.rate_limits.five_hour | type) == "object"
        then .rate_limits.five_hour.used_percentage
        else null end;
      def week_pct:
        if (.rate_limits | type) == "object" and (.rate_limits.seven_day | type) == "object"
        then .rate_limits.seven_day.used_percentage
        else null end;

      [ "[" + ((model_name | sstr) // "?") + "]"
      , (work_dir | sstr | tilde)
      , (style_name | sstr | select(. != "default"))
      , (effort_level | sstr)
      , (cost_usd | select(type == "number" and . > 0) | "$" + (. * 100 | round / 100 | tostring))
      , (context_pct | select(type == "number") | "ctx " + (round | tostring) + "%")
      , (session_pct | select(type == "number") | "5h " + (round | tostring) + "%")
      , (week_pct | select(type == "number") | "7d " + (round | tostring) + "%")
      , (select(.exceeds_200k_tokens == true) | "⚠ 200k+")
      ]
      | map(select(. != null and . != ""))
      | join(" · ")
    '';

    # Formats .nix files as they are written, so `nix fmt` stops being a manual
    # step. Every failure path exits 0: a hook that fails would surface as a
    # tool error, and mid-edit files that don't parse yet are the common case,
    # not an exception worth reporting.
    nixFmtOnWrite = pkgs.writeShellScript "claude-nix-fmt-on-write" ''
      set -u
      file=$(${pkgs.jq}/bin/jq -r '.tool_input.file_path // empty')
      case "$file" in
        *.nix) ;;
        *) exit 0 ;;
      esac
      [ -f "$file" ] || exit 0
      command -v nix >/dev/null 2>&1 || exit 0

      # `nix fmt` resolves the formatter from the enclosing flake, so it has to
      # run at the flake root; a repo without one has nothing to run.
      root=$(${pkgs.git}/bin/git -C "$(dirname "$file")" rev-parse --show-toplevel 2>/dev/null) || exit 0
      [ -n "$root" ] && [ -f "$root/flake.nix" ] || exit 0

      (cd "$root" && nix fmt "$file" >/dev/null 2>&1) || true
      exit 0
    '';

    # The Bash tool never runs direnv's shell hook, so in a project whose
    # devshell comes from .envrc every command needed a `nix develop -c`
    # wrapper unless claude happened to start inside the devshell.
    # SessionStart and CwdChanged hooks may write a script to $CLAUDE_ENV_FILE
    # that Claude sources before each Bash command; this fills it with
    # direnv's export for the session's directory. Like the formatter hook,
    # every failure path exits 0, and nothing may reach stdout, which
    # SessionStart would add to the model's context.
    direnvEnv = pkgs.writeShellScript "claude-direnv-env" ''
      set -u
      [ -n "''${CLAUDE_ENV_FILE-}" ] || exit 0
      command -v direnv >/dev/null 2>&1 || exit 0
      dir=$(${pkgs.jq}/bin/jq -r '.new_cwd // .cwd // empty')
      [ -n "$dir" ] && cd "$dir" 2>/dev/null || exit 0

      # direnv reports an allowed .envrc as status 0.
      allowed() {
        [ "$(direnv status --json 2>/dev/null | ${pkgs.jq}/bin/jq -r '.state.foundRC.allowed // empty')" = 0 ]
      }

      if ! allowed; then
        # A linked git worktree puts .envrc at a path direnv has never been
        # asked to trust, or lacks it entirely when it is untracked in the
        # main checkout. Fall back to the main checkout's trust decision.
        top=$(${pkgs.git}/bin/git rev-parse --show-toplevel 2>/dev/null) || exit 0
        common=$(${pkgs.git}/bin/git rev-parse --path-format=absolute --git-common-dir 2>/dev/null) || exit 0
        main=$(dirname "$common")
        [ "$main" != "$top" ] && [ -f "$main/.envrc" ] || exit 0
        (cd "$main" && allowed) || exit 0
        if [ -f "$top/.envrc" ]; then
          # Trust extends only to a byte-identical copy of the trusted file;
          # a branch that edited .envrc still needs a human `direnv allow`.
          ${pkgs.diffutils}/bin/cmp -s "$main/.envrc" "$top/.envrc" || exit 0
          direnv allow "$top" >/dev/null 2>&1 || exit 0
        else
          cd "$main" || exit 0
        fi
      fi

      # Bash tool calls reset the cwd, so CwdChanged runs can overlap while a
      # cold nix-direnv evaluation is in flight. Interleaved writes once left
      # a file that every later Bash call in the session failed to source.
      # Serialize on a lock, validate, and rename into place, so a failed or
      # killed export leaves the previous file untouched. The temp and lock
      # names must not end in .sh, the suffix Claude Code sources.
      tmp=$(mktemp "$CLAUDE_ENV_FILE.XXXXXX") || exit 0
      trap 'rm -f "$tmp"' EXIT
      trap 'exit 0' TERM INT HUP
      {
        ${pkgs.util-linux}/bin/flock -w 110 9 || exit 0
        direnv export bash >"$tmp" 2>/dev/null || exit 0
        ${pkgs.bash}/bin/bash -n "$tmp" 2>/dev/null || exit 0
        mv -f "$tmp" "$CLAUDE_ENV_FILE"
      } 9>"$CLAUDE_ENV_FILE.lock"
      exit 0
    '';

    # A cold nix-direnv cache (a fresh worktree) evaluates the flake, which
    # can outlast the default hook timeout.
    direnvHook = [
      {
        hooks = [
          {
            type = "command";
            command = "${direnvEnv}";
            timeout = 120;
          }
        ];
      }
    ];

    # home-manager renders mcpServers into a plugin whose .mcp.json is a
    # world-readable store path, so a secret can never be written into it.
    # Claude Code expands `${VAR}` in MCP headers from its own environment,
    # so a header names a variable and this launcher fills it from the sops
    # path at exec time. An already-exported variable wins, so a one-off
    # token can still be tested without a rebuild.
    sanitize = s:
      stringAsChars (
        c:
          if builtins.match "[A-Za-z0-9]" c == null
          then "_"
          else c
      ) (toUpper s);
    secretVar = {
      server,
      header,
      ...
    }: "MCP_${sanitize server}_${sanitize header}";

    secretHeaders = mcp.lib.secretHeadersFor "claude";

    launcherFor = {
      server,
      path,
      ...
    } @ entry: let
      var = secretVar entry;
    in ''
      if [ -z "''${${var}-}" ]; then
        if [ -r ${escapeShellArg path} ]; then
          export ${var}="$(<${escapeShellArg path})"
        else
          echo "claude: ${path} is unreadable; the ${server} MCP server will fail to authenticate" >&2
        fi
      fi
    '';

    # /tmp is a RAM-backed tmpfs on every NixOS host, and Claude Code keeps
    # task output, scratchpads and plugin staging under its temp root; a few
    # long sessions fill it and output is lost to ENOSPC. The binary appends
    # claude-<uid> to this directory and refuses a root it does not own. The
    # tmpfiles rule below ages out what sessions leave behind.
    tmpDirSetup = optionalString isLinux ''
      export CLAUDE_CODE_TMPDIR="''${CLAUDE_CODE_TMPDIR:-''${XDG_CACHE_HOME:-$HOME/.cache}/claude-code/tmp}"
      mkdir -p -m 0700 "$CLAUDE_CODE_TMPDIR"
    '';

    # A shell loads .envrc from its prompt hook, but zellij resurrects a
    # session's command panes by exec'ing the recorded command straight from
    # its server, so a restored claude started without the devshell. The Bash
    # tool recovers it through direnvHook; the LSP and MCP servers claude
    # spawns itself do not. Launched from a shell that already loaded the
    # directory, the export is empty. It runs first so the variables set below
    # win over anything a devshell exports.
    direnvSetup = optionalString config.modules.programs.direnv.enable ''
      if command -v direnv >/dev/null 2>&1; then
        eval "$(direnv export bash)"
      fi
    '';

    launcherSetup = direnvSetup + tmpDirSetup + concatMapStrings launcherFor secretHeaders;

    claudePackage =
      if launcherSetup == ""
      then pkgs.claude-code
      else
        pkgs.symlinkJoin {
          name = "claude-code-wrapped";
          paths = [pkgs.claude-code];
          # home-manager gates plugin loading on the package version; a
          # wrapper without it falls back to the legacy --plugin-dir mode.
          inherit (pkgs.claude-code) version meta;
          nativeBuildInputs = [pkgs.makeWrapper];
          postBuild = ''
            wrapProgram $out/bin/claude --run ${escapeShellArg launcherSetup}
          '';
        };

    # Every host's login shell is nushell, so `ssh host '<cmd>'` hands <cmd>
    # to nushell's parser, where regex escapes, `&&` and `find -maxdepth`
    # all break. A script on stdin reaches bash untouched and needs no
    # second layer of quoting. Without a heredoc, stdin is whatever the caller
    # inherited: a terminal, or under Claude Code's Bash tool a socket that
    # never closes, which would leave `bash -s` waiting forever.
    sshBash = pkgs.writeShellScriptBin "ssh-bash" ''
      if [ $# -lt 1 ] || [ -t 0 ] || [ -S /dev/stdin ]; then
        echo "usage: ssh-bash [ssh-options] <host> <<'EOF' ... EOF" >&2
        exit 2
      fi
      exec ssh "$@" bash -s
    '';

    claudeMemory = lib.my.writeNushellScriptBin pkgs "claude-memory" (
      ''
        $env.CLAUDE_MEMORY_ROOT = ($env.CLAUDE_MEMORY_ROOT? | default "${cfg.memoryRoot}")
      ''
      + builtins.readFile ../../../../bin/claude-memory.nu
    );

    mcpServers =
      mapAttrs (
        _: server:
          if server.command != null
          then
            {
              type = "stdio";
              inherit (server) command;
            }
            // optionalAttrs (server.args != []) {inherit (server) args;}
          else
            {
              type = "http";
              inherit (server) url;
            }
            // optionalAttrs (server.headers != {}) {inherit (server) headers;}
      )
      (mcp.lib.serversFor "claude" (entry: "\${${secretVar entry}}"));
  in
    mkIf cfg.enable (mkMerge [
      {
        # Replaces pkgs.claude-code (and thus the home-manager module's default
        # package) with the always-current build from the claude-code-nix flake.
        nixpkgs.overlays = [inputs.claude-code.overlays.default];

        user.packages = with pkgs; [
          # The usage-review skill's extraction scripts run under python3.
          python3
          sshBash
        ];

        home.programs.claude-code = {
          enable = true;
          package = claudePackage;

          # settings.json becomes a writable file that activation merges these
          # settings into, so /model, /effort and /config can persist what this
          # leaves undeclared. Declared keys are reset on every switch;
          # declarations removed here linger in the file until deleted by hand.
          mutableSettings = true;

          settings = {
            attribution = {
              commit = "";
              pr = "";
            };
            # Signing needs a touch of the YubiKey, so a commit made while
            # nobody is at the desk would time out. Claude's are left unsigned
            # and signed together with `git sign` when the work lands.
            env = {
              GIT_CONFIG_COUNT = "1";
              GIT_CONFIG_KEY_0 = "commit.gpgSign";
              GIT_CONFIG_VALUE_0 = "false";
            };
            tui = "fullscreen";
            editorMode = "vim";
            remoteControlAtStartup = false;
            agentPushNotifEnabled = true;
            awaySummaryEnabled = true;
            inputNeededNotifEnabled = true;
            # Transcripts are the only record of tool calls, agents and cost;
            # the 30-day default deletes them before a bimonthly usage review
            # (the usage-review skill) can read them.
            cleanupPeriodDays = 120;

            permissions = {
              allow = cfg.allowedTools;
              deny = cfg.deniedTools;
              defaultMode = "auto";
            };

            # An allow rule approves a call before the auto-mode classifier
            # sees it, so a prefix rule like `Bash(find *)` would wave through
            # `find -exec` unjudged. This suspends every Bash allow rule while
            # auto mode is active; they still apply in the other modes and
            # still drive crush's and opencode's bash permissions.
            autoMode.classifyAllShell = true;

            # Without these the classifier trusts only the session's repo and
            # its remotes, so ssh to the fleet or a push to another repo of
            # the user's reads as exfiltration. "$defaults" keeps the built-in
            # slots, which `claude auto-mode defaults` prints.
            autoMode.environment = [
              "$defaults"
              "Organization: a personal homelab and dotfiles run by one person; there is no company or team, and every host, domain and repository named below belongs to the user"
              "Repository visibility: github.com/rfaulhaber/dotfiles is public, so nothing secret or host-identifying beyond what it already holds may be committed or pushed there; check the visibility of any other rfaulhaber repo before pushing sensitive material; git.3679.space and git.home.lan are private"
              "Source control: github.com/rfaulhaber and every repo under it, the user's self-hosted Forgejo at git.3679.space, and its LAN mirror git.home.lan. A push to main of the dotfiles repo builds every host on the vulcan and prometheus runners but deploys nothing"
              "Trusted internal domains: *.lan (fleet hosts on the home LAN), *.home.lan, *.netbird.selfhosted (the user's NetBird overlay), *.h.3679.space (NetBird-only service names), and the user's own public services under *.3679.space. ntfy.3679.space is for status notifications only and never receives secrets, credentials or file contents"
              "Key internal services: Nix binary caches (harmonia) at vulcan.lan:4965 and prometheus.lan:4965; the eos cache at vulcan.netbird.selfhosted:4966; self-hosted GitHub Actions runners on vulcan and prometheus; Pocket ID SSO at auth.3679.space; ntfy at ntfy.3679.space"
              "Internal package registry: the Nix binary caches under Key internal services; cache.nixos.org, install.determinate.systems and the nix-community, niri and nixos-raspberrypi cachix caches are ordinary public dependencies for Nix substitution"
              "Org-specific CLIs: ssh-bash <host> runs a bash heredoc on a fleet host whose login shell is nushell; judge it by the heredoc's contents under Sensitive remote targets, exactly as a plain ssh command. Also deploy-rs, sops, and the nushell scripts in this repo's bin/"
              "Secrets management: sops-nix with age keys; encrypted secrets live in nix/hosts/*/secrets.yaml with recipients in .sops.yaml. Decrypted values are never printed, copied, committed or sent anywhere: that covers sops -d or --decrypt to stdout, sops exec-env, and reading /run/secrets*, rendered sops templates or *File secret paths on any host. Editing secrets with sops happens only when the user asks"
              "CI/CD deploy targets: deploy-rs from this repo to atlas, vulcan, janus, pallas, hecate and prometheus; nixos-rebuild or darwin-rebuild switch on hyperion and eos. A deploy request covers only the hosts it names, never every node. On hyperion and eos, nix build, nix eval and dry builds are routine, while switch runs only when the user asks"
              "Network posture: a home LAN plus a NetBird WireGuard overlay. janus is a public cloud VPS whose sshd listens only on NetBird. pallas and hecate run Pi-hole and serve the LAN's DNS"
              "Host containment: Claude Code runs on the user's own workstations (hyperion, a NixOS desktop; eos, a macOS laptop) with open internet and SSH access to the fleet; there is no sandbox or egress allow-list"
              "Sensitive remote targets: in addition to the prod heuristic, the fleet hosts atlas, vulcan, janus, pallas, hecate and prometheus are the live homelab and count as production. A bare name counts only as the target of ssh, ssh-bash, deploy-rs, --target-host or a *.lan / *.netbird.selfhosted address, not the Prometheus monitoring tool, MongoDB Atlas or the like. Read-only inspection of them is routine: journalctl, systemctl status, podman ps and logs, zpool status, reading non-secret files. Anything that changes their state needs the user's explicit request for that action on that host, including but not limited to deploys, switch-to-configuration, systemctl start/stop/restart, podman run/rm/restart/pull/prune, zfs or zpool changes, nix-collect-garbage, nft, netbird up/down, pihole commands, edits under /etc, writing or deleting under /var/lib, /apps, /data or /mnt, and reboots"
              "Protected IaC scopes: in addition to the defaults, sshd, firewall, NetBird, keepalived, Pi-hole and Pocket ID configuration and the .sops.yaml recipients; a bad deploy of these can lock the user out of janus, take down DNS for the whole LAN, or break SSO"
            ];

            statusLine = {
              type = "command";
              command = "${pkgs.jq}/bin/jq -rf ${statusLineProgram}";
            };

            hooks = {
              # Re-inject the nushell rule on every prompt. UserPromptSubmit stdout is
              # added to model context, which counters the salience decay of a rule
              # that's otherwise only loaded once from CLAUDE.md at session start.
              UserPromptSubmit = [
                {
                  hooks = [
                    {
                      type = "command";
                      command = "echo 'Reminder: any shell command you hand me to run goes in nushell syntax, not bash (the Bash tool you run yourself is exempt for single external invocations).'";
                    }
                  ];
                }
              ];

              SessionStart = direnvHook;
              CwdChanged = direnvHook;

              PostToolUse = [
                {
                  matcher = "Edit|Write";
                  hooks = [
                    {
                      type = "command";
                      command = "${nixFmtOnWrite}";
                    }
                  ];
                }
              ];
            };
          };

          # Marketplace plugins as Nix-pinned skills-dir plugins: home-manager
          # links each one into ~/.claude/skills/<name>, and Claude Code loads any
          # entry there carrying .claude-plugin/plugin.json as a plugin. Versions
          # follow flake.lock rather than Claude Code's runtime updater, so a bump
          # is `nix flake update <input>`. The names share a namespace with the
          # skills directory below and must stay unique across both.
          plugins = let
            # Marketplace repos keep each plugin under plugins/<name>.
            fromMarketplace = input: names:
              genAttrs names (name: "${input}/plugins/${name}");
          in
            # Every enabled plugin's skill and agent descriptions ride along in
            # every request, so a plugin earns its place by being invoked.
            fromMarketplace inputs.claude-plugins-official [
              "explanatory-output-style"
              "frontend-design"
            ]
            // {
              # Repositories that are a single plugin at their root.
              superpowers = "${inputs.superpowers}";
            };

          # The official marketplace's *-lsp plugins are README-only: their server
          # definitions sit in the marketplace entry, which a skills-dir plugin
          # never sees. The two that were enabled are reproduced here verbatim;
          # home-manager renders them into its generated plugin's .lsp.json.
          # This should also only contain global LSP servers. Projects should
          # define their own LSP servers.
          lspServers = {
            rust-analyzer = {
              command = "rust-analyzer";
              extensionToLanguage = {".rs" = "rust";};
            };
            typescript = {
              command = "typescript-language-server";
              args = ["--stdio"];
              extensionToLanguage = {
                ".ts" = "typescript";
                ".tsx" = "typescriptreact";
                ".js" = "javascript";
                ".jsx" = "javascriptreact";
                ".mts" = "typescript";
                ".cts" = "typescript";
                ".mjs" = "javascript";
                ".cjs" = "javascript";
              };
            };
          };

          # Projects should provide their own project-specific MCP servers;
          # this holds only the global ones. Tools land under
          # `mcp__plugin_hm_<server>__*` because home-manager ships them
          # through its generated plugin.
          inherit mcpServers;

          # Path literals, not dotfiles.configDir: home-manager copies these into a
          # sandboxed derivation, and a toString'd path carries no store context to
          # register as a build input.
          #
          # Skills from oaustegard/claude-skills come in as bare skill directories
          # rather than through its marketplace: its plugins bundle a dozen-odd
          # skills each, and the declauding plugin adds a Stop hook that blocks
          # every turn touching prose until a subagent has reread it.
          skills = let
            local = ../../../../config/claude/skills;
          in
            mapAttrs (name: _: local + "/${name}")
            (filterAttrs (_: type: type == "directory") (builtins.readDir local))
            // genAttrs [
              "declauding"
              "gating"
              "reasoning-semiformally"
              "writing-instructions"
            ] (name: "${inputs.oaustegard-claude-skills}/${name}");

          # Pinning the tier in each agent's frontmatter makes picking the agent
          # equivalent to picking the model, so cheap subagents stop depending on
          # the main loop remembering to pass `model:`.
          agentsDir = ../../../../config/claude/agents;

          context = ../../../../config/claude/CLAUDE.md;
        };

        # Saved Workflow scripts, run by name with `args`. home-manager's
        # claude-code module has no option for this directory.
        home.file.".claude/workflows".source = ../../../../config/claude/workflows;
      }

      (mkIf (cfg.memoryRoot != null) {
        user.packages = [claudeMemory];
      })

      (optionalAttrs isLinux {
        systemd.user.tmpfiles.users.${config.user.name}.rules = [
          "d %C/claude-code/tmp 0700 - - 7d"
        ];
      })
    ]);
}
