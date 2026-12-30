{
  config,
  lib,
  pkgs,
  inputs,
  isDarwin,
  ...
}: let
  cfg = config.modules.programs.t3code;
  # Wrapped in place rather than through a new launcher: on Linux the app
  # registers its t3code:// handler with the absolute path of this binary, so a
  # flag added anywhere else would be missing when a link starts it.
  package =
    if cfg.scaleFactor == null
    then cfg.package
    else
      cfg.package.overrideAttrs (old: {
        postInstall =
          (old.postInstall or "")
          + ''
            wrapProgram "$desktop/bin/t3code-desktop" \
              --add-flags "--force-device-scale-factor=${toString cfg.scaleFactor}"
          '';
      });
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

    scaleFactor = lib.mkOption {
      type = lib.types.nullOr lib.types.numbers.positive;
      default = null;
      example = 1.5;
      description = ''
        (Linux only) Scale of the desktop app's interface, for HiDPI outputs
        the compositor runs at scale 1. Null passes no scale, but the app
        remembers the last one it was given in
        ~/.t3/userdata/linux-device-scale-factor; delete that file as well to
        follow the compositor's scale again.
      '';
    };
  };

  config = lib.mkIf cfg.enable {
    user.packages = [
      package
      package.desktop
    ];

    # Finder and Launchpad don't look in the user profile.
    home.file.t3codeApp = let
      app = "${package.unwrapped.appName}.app";
    in
      lib.mkIf isDarwin {
        source = "${package.desktop}/Applications/${app}";
        target = "${config.user.home}/Applications/${app}";
      };
  };
}
