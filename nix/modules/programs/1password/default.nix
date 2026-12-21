{
  config,
  lib,
  pkgs,
  isLinux,
  ...
}:
with lib;
let
  cfg = config.modules.programs._1password;
in {
  options.modules.programs._1password = {
    enable = mkEnableOption false;
    beta = mkOption {
      type = types.bool;
      default = false;
      description = "If true, uses 1password beta.";
    };
    autostart = mkOption {
      type = types.bool;
      default = false;
      description = "(Linux only) If true, will autostart 1password gui.";
    };
  };
  config = mkIf cfg.enable {
    programs = {
      _1password.enable = true;

      _1password-gui =
        {
          enable = true;
        }
        // lib.optionalAttrs isLinux {
          polkitPolicyOwners = [config.user.name];
        }
        // lib.optionalAttrs cfg.beta {
          package = pkgs._1password-gui-beta;
        };
    };

    # Allow Firefox Developer Edition for native messaging on NixOS
    # 1Password verifies browser paths, but NixOS store paths aren't recognized by default
    # NB that the documentation on the NixOS wiki is misleading about this point:
    # it says that Firefox is supported by default, however apparently variants of the standard Firefox are not
    environment.etc = lib.optionalAttrs isLinux {
      "1password/custom_allowed_browsers" = {
        text = "firefox-devedition";
        mode = "0755";
      };
    };

    modules = lib.optionalAttrs isLinux {
      desktop.autostart.entries = lib.optionals cfg.autostart [
        # in 8.12.36, this changed from 1password.desktop to a java-like fqp name
        "${config.programs._1password-gui.package}/share/applications/com.onepassword.OnePassword.desktop"
      ];
    };
  };
}
