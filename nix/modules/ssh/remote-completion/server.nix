{
  config,
  lib,
  pkgs,
  ...
}: let
  inherit (lib) mkEnableOption mkOption types mkIf;
  cfg = config.modules.services.ssh.server.remoteCompletion;
  serverCfg = config.modules.services.ssh.server;

  lister = lib.my.writeNushellScriptBin pkgs "remote-path-list" ''
    const HEAD = "${pkgs.coreutils}/bin/head"

    ${builtins.readFile ./list.nu}
  '';

  keyMaterial = key: lib.findFirst (lib.hasPrefix "AAAA") key (lib.splitString " " key);
  loginKeys =
    lib.optionals serverCfg.useDefaultKeys (import ../keys.nix) ++ serverCfg.extraKeys;
  promotedKeys =
    lib.filter
    (key: lib.elem (keyMaterial key) (map keyMaterial loginKeys))
    cfg.authorizedKeys;

  # Completion can't stop to wait for a touch, so a FIDO key must be accepted
  # without proof of user presence or it could never complete anything. The
  # token holds the private key, so a copied key file is still useless.
  isSecurityKey = key: lib.any (lib.hasPrefix "sk-") (lib.splitString " " key);
  keyOptions = key:
    lib.concatStringsSep "," (
      ["restrict"]
      ++ lib.optional (isSecurityKey key) "no-touch-required"
      ++ [''command="${lib.getExe lister} --limit ${toString cfg.maxEntries}"'']
    );
in {
  options.modules.services.ssh.server.remoteCompletion = {
    enable = mkEnableOption ''
      remote path completion: clients holding one of `authorizedKeys` may list
      directories here as the primary user, and do nothing else
    '';

    authorizedKeys = mkOption {
      description = ''
        Public keys allowed to list directories. Each is pinned to the lister
        by a forced command under `restrict`, so it can't open a shell, forward
        ports or allocate a terminal. FIDO keys (`sk-ssh-ed25519`,
        `sk-ecdsa-sha2-nistp256`) are also marked `no-touch-required`, and only
        work if they were created with `ssh-keygen -O no-touch-required`.
      '';
      type = types.listOf types.str;
      default = import ./keys.nix;
    };

    maxEntries = mkOption {
      description = "The most entries one request returns.";
      type = types.ints.positive;
      default = 500;
    };
  };

  config = mkIf cfg.enable {
    assertions = [
      {
        assertion = serverCfg.enable;
        message = "modules.services.ssh.server.remoteCompletion needs modules.services.ssh.server.enable";
      }
      {
        assertion = cfg.authorizedKeys != [];
        message = "modules.services.ssh.server.remoteCompletion is enabled but authorizedKeys is empty: add a client's key to nix/modules/ssh/remote-completion/keys.nix";
      }
      {
        # sshd honors the first authorized_keys line matching a key, so one
        # listed as a login key too could log in unrestricted.
        assertion = promotedKeys == [];
        message = "remote-completion keys must not also be login keys: ${lib.concatStringsSep ", " promotedKeys}";
      }
    ];

    user.openssh.authorizedKeys.keys =
      map (
        key: "${keyOptions key} ${key}"
      )
      cfg.authorizedKeys;
  };
}
