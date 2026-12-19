{
  config,
  lib,
  pkgs,
  ...
}: let
  inherit (lib) mkEnableOption mkOption types mkIf;
  cfg = config.modules.services.ssh.client.remoteCompletion;
  sshCfg = config.modules.services.ssh.client;
  fleet = import ../fleet.nix;
  hostKeys = import ../host-keys.nix;

  # The aliases client.nix gives each host: the bare name goes over the LAN,
  # or over netbird for a host with no LAN address, and `<name>-netbird`
  # always goes over netbird. Both check the host key under the bare name.
  aliasesFor = name: let
    host = fleet.hosts.${name};
    viaNetbird = {
      hostName = fleet.netbirdName name;
      inherit (host) port;
      hostKeyAlias = name;
    };
  in
    if host.address == null
    then {${name} = viaNetbird;}
    else {
      ${name} = viaNetbird // {hostName = host.address;};
      "${name}-netbird" = viaNetbird;
    };

  # Trusting only the opted-in hosts' pinned keys means a host absent from
  # `hosts` can't be reached even through a stray alias.
  knownHosts =
    pkgs.writeText "remote-completion-known-hosts"
    (lib.concatMapStrings (name: lib.concatMapStrings (key: "${name} ${key}\n") hostKeys.${name}) cfg.hosts);

  settings = {
    inherit (cfg) commands keyFile timeout maxEntries sshCommands;
    user = config.user.name;
    # Where the fleet's NixOS hosts keep commands and unit files. Every system
    # unit is linked into /etc/systemd/system, so listing it covers them all.
    commandDirs = [
      "/run/wrappers/bin"
      "/etc/profiles/per-user/${config.user.name}/bin"
      "/run/current-system/sw/bin"
    ];
    unitDirs = ["/etc/systemd/system" "/run/systemd/transient"];
    userUnitDirs = ["/etc/systemd/user" "~/.config/systemd/user"];
    hosts = lib.foldl' (acc: name: acc // aliasesFor name) {} cfg.hosts;
    ssh = "${pkgs.openssh}/bin/ssh";
    timeoutBin = "${pkgs.coreutils}/bin/timeout";
    knownHosts = "${knownHosts}";
    inherit (fleet) hostKeyAlgorithms;
    controlPath = "${sshCfg.sshPath}/remote-completion-%C";
  };

  completer = pkgs.writeText "remote-completion.nu" ''
    const REMOTE_COMPLETION = ${builtins.toJSON settings}

    ${builtins.readFile ./complete.nu}
  '';
in {
  options.modules.services.ssh.client.remoteCompletion = {
    enable = mkEnableOption ''
      Tab completion of `host:path` arguments from the remote filesystem, for
      hosts that enable `modules.services.ssh.server.remoteCompletion`
    '';

    hosts = mkOption {
      description = ''
        Fleet hosts to complete paths on, each of which must enable the server
        side and authorize this client's key. Both of a host's aliases
        (`atlas` and `atlas-netbird`) complete.
      '';
      type = types.listOf (types.enum (builtins.attrNames fleet.hosts));
      default = [];
    };

    keyFile = mkOption {
      description = ''
        Private key used only for completion. It must have no passphrase,
        since completion can't prompt, and its public half belongs in
        `nix/modules/ssh/remote-completion/keys.nix`, never in the login keys.
        A FIDO key (`ssh-keygen -t ed25519-sk -O no-touch-required`) keeps the
        private key on the token, so the file alone is useless; completion
        then works only while the token is plugged in.
      '';
      type = types.str;
      default = "${sshCfg.sshPath}/id_remote_completion";
    };

    commands = mkOption {
      description = "Commands whose `host:path` arguments complete remotely.";
      type = types.listOf types.str;
      default = ["scp" "rsync" "sftp"];
    };

    sshCommands = mkOption {
      description = ''
        Also complete the remote command of `ssh host '…'`: command names,
        systemd units after `journalctl -u` or a systemctl verb, paths, and
        flags. Units are the installed ones, not the running ones, because the
        completion key can only list directories.
      '';
      type = types.bool;
      default = false;
    };

    timeout = mkOption {
      description = "Seconds a completion may take before it gives up empty.";
      type = types.ints.positive;
      default = 3;
    };

    maxEntries = mkOption {
      description = "The most entries a completion menu shows.";
      type = types.ints.positive;
      default = 500;
    };
  };

  config = mkIf cfg.enable {
    assertions = [
      {
        assertion = sshCfg.enable;
        message = "modules.services.ssh.client.remoteCompletion needs modules.services.ssh.client.enable";
      }
      {
        assertion = config.modules.programs.nushell.enable;
        message = "modules.services.ssh.client.remoteCompletion is a nushell completer and needs modules.programs.nushell.enable";
      }
      {
        assertion = cfg.hosts != [];
        message = "modules.services.ssh.client.remoteCompletion is enabled but lists no hosts";
      }
    ];

    # carapace's hook (default order) installs its completer only when none is
    # set yet, so this has to run after it to wrap it rather than pre-empt it.
    home.programs.nushell.extraConfig = lib.mkOrder 1200 "source ${completer}";
  };
}
