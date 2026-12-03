{
  config,
  lib,
  pkgs,
  inputs,
  hostDir,
  isLinux,
  isDarwin,
  ...
}:
with lib; let
  cfg = config.modules.programs.sops;
in {
  imports =
    lib.optionals isLinux [
      inputs.sops-nix.nixosModules.sops
    ]
    ++ lib.optionals isDarwin [
      inputs.sops-nix.darwinModules.sops
    ];
  options.modules.programs.sops = {
    enable = mkEnableOption false;
    secrets = mkOption {
      description = "Secrets associated with this host. Passthrough attributes to `sops.secrets.<secret>...`";
      type = types.attrs;
      default = {};
    };
    keyFile = mkOption {
      description = ''
        age identity file sops-nix decrypts with at activation. It holds the
        host's post-quantum identity, which nothing else can regenerate, so it
        has to be backed up and restored across a reinstall like any other
        host secret.
      '';
      type = types.nullOr types.str;
      default = "/etc/sops/age/host.age";
    };
    sshKeyPaths = mkOption {
      description = ''
        SSH host keys sops-nix converts into age identities. Empty by default:
        the conversion only yields classic X25519 identities, and every
        recipient in .sops.yaml is post-quantum.
      '';
      type = types.listOf types.str;
      default = [];
    };
    userKeyFile = mkOption {
      description = ''
        age identity file the `sops` CLI reads when the primary user edits
        secrets by hand, as opposed to `keyFile`, which sops-nix uses at
        activation. Exported as `SOPS_AGE_KEY_FILE` into the user's shell;
        `null` leaves sops to its platform default.
      '';
      type = types.nullOr types.str;
      default = "${config.user.home}/.config/sops/age/keys.txt";
    };
  };

  config = mkIf cfg.enable {
    assertions = [
      {
        assertion = builtins.pathExists (hostDir + "/secrets.yaml");
        message = "$host/secrets.yaml must exist";
      }
    ];

    sops = {
      inherit (cfg) secrets;
      # Path arithmetic, NOT "${hostDir}/secrets.yaml": interpolating the
      # directory path copies the entire host dir into the store, so any edit
      # to any file under nix/hosts/<host>/ would rehash the sops manifest and
      # with it the host's toplevel. The concatenated path copies only the one
      # file.
      defaultSopsFile = hostDir + "/secrets.yaml";
      age =
        {
          inherit (cfg) sshKeyPaths;
        }
        // lib.optionalAttrs (cfg.keyFile != null) {
          inherit (cfg) keyFile;
        };
      # No secret is PGP-encrypted. Left at its default, sops-nix imports every
      # RSA SSH host key into a GPG keyring at each activation.
      gnupg.sshKeyPaths = [];
    };

    # sops looks for the user identity in ~/.config/sops/age/keys.txt on Linux
    # but ~/Library/Application Support/sops/age/keys.txt on macOS. The file
    # lives at the ~/.config path on every host, so pin it instead of leaning
    # on the Linux default. Set through home-manager directly: `home.programs`
    # is a shallow-merged attrs alias (see options.nix), so a key added under
    # `home.programs.nushell` here would clobber the nushell module's definition.
    home-manager.users.${config.user.name}.programs.nushell.environmentVariables = mkIf (cfg.userKeyFile != null) {
      SOPS_AGE_KEY_FILE = cfg.userKeyFile;
    };

    user.packages = with pkgs; [
      sops
      rage
    ];
  };
}
