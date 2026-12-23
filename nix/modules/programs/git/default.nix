{
  config,
  lib,
  pkgs,
  ...
}: let
  inherit (lib) mkEnableOption mkOption types mkIf optionals;
  cfg = config.modules.programs.git;

  gitSign =
    builtins.readFile ../../../../bin/git-sign.nu
    |> lib.my.writeNushellScriptBin pkgs "git-sign";
in {
  options.modules.programs.git = {
    enable = mkEnableOption false;
    useFull = mkOption {
      type = types.bool;
      default = false;
      description = "Set to true to allow use of the full Git installation.";
      example = false;
    };
    useDelta = mkOption {
      type = types.bool;
      default = false;
      description = "Use delta for git diffing.";
      example = false;
    };

    useJJ = mkOption {
      type = types.bool;
      default = false;
      description = "Use Jujutsu with Git.";
    };
  };

  config = mkIf cfg.enable {
    home.programs = {
      git = {
        enable = true;
        package = mkIf cfg.useFull pkgs.gitFull;
        settings = {
          user = {
            name = config.userInfo.fullName;
            email = config.userInfo.primaryEmail;
          };
          init.defaultBranch = "main";
          merge.conflictStyle = "zdiff3";
          push.autoSetupRemote = true;
          fetch.prune = true;
          # Defined here instead of through home-manager's `hooks` option,
          # which sets core.hooksPath: a repository that sets its own would
          # silently drop the check. git runs this one alongside those hooks.
          hook.signed-commits = {
            event = "pre-push";
            command = "${gitSign}/bin/git-sign check-push";
          };
        };

        signing = {
          signByDefault = true;
          key = config.userInfo.primaryGPGKey;
          format = "openpgp";
        };
      };
      delta = mkIf cfg.useDelta {
        enable = true;
        enableGitIntegration = true;
        options.line-numbers = true;
      };
    };

    user.packages = [gitSign] ++ optionals cfg.useJJ [pkgs.jujutsu];
  };
}
