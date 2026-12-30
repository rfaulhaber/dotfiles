{
  config,
  lib,
  pkgs,
  inputs,
  ...
}: let
  cfg = config.modules.programs.t3code;
in {
  options.modules.programs.t3code = {
    enable = lib.mkEnableOption "T3 Code, a desktop and web interface for coding agents";

    package = lib.mkOption {
      type = lib.types.package;
      # The flake's wrapper puts its own Claude Code, Codex, Grok and OpenCode
      # ahead of PATH, which would bypass the claude module's launcher and the
      # MCP credentials it exports. With no bundled providers T3 Code runs
      # whichever agents are installed, and only the thin wrapper is rebuilt:
      # the app itself still comes from the flake's binary cache.
      default = inputs.llm-agents.packages.${pkgs.stdenv.hostPlatform.system}.t3code.override {
        providerPackages = [];
      };
      defaultText = lib.literalExpression "inputs.llm-agents.packages.\${system}.t3code.override { providerPackages = []; }";
      description = ''
        The T3 Code package. Its default output is the `t3` command and server;
        its `desktop` output is the desktop app.
      '';
    };
  };

  config = lib.mkIf cfg.enable {
    user.packages = [
      cfg.package
      cfg.package.desktop
    ];
  };
}
