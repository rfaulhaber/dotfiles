{
  config,
  lib,
  ...
}: let
  cfg = config.modules.services.login-passwords;
  secretName = name: "users/${name}-password-hash";
  # root needs its own hash, or it is locked and sulogin refuses the rescue
  # and emergency targets.
  accounts = ["root" config.user.name];
in {
  options.modules.services.login-passwords = {
    enable = lib.mkEnableOption ''
      login passwords declared in sops. Expects a yescrypt hash under
      `users/<name>-password-hash` in the host's secrets.yaml for root and the
      primary user. `passwd` changes are reverted at the next activation, and
      accounts not declared in Nix are removed
    '';
  };

  config = lib.mkIf cfg.enable {
    assertions = [
      {
        assertion = config.modules.programs.sops.enable;
        message = "modules.services.login-passwords requires modules.programs.sops.enable";
      }
    ];

    # Decrypted before the activation script writes /etc/shadow.
    sops.secrets = lib.genAttrs (map secretName accounts) (_: {neededForUsers = true;});

    users = {
      # hashedPasswordFile only reaches an account that already exists when
      # users are immutable.
      mutableUsers = false;
      users = lib.genAttrs accounts (name: {
        hashedPasswordFile = config.sops.secrets.${secretName name}.path;
      });
    };
  };
}
