{
  config,
  lib,
  pkgs,
  ...
}:
with lib;
let
  cfg = config.modules.services.ssh.server;
in {
  options.modules.services.ssh.server = {
    enable = mkOption {
      description = "If true, enables SSH server.";
      type = types.bool;
      default = false;
    };

    useDefaultKeys = mkOption {
      description = "If true, loads the keys in keys.nix.";
      type = types.bool;
      default = true;
    };

    extraKeys = mkOption {
      description = "Additional SSH keys to configure.";
      type = types.listOf types.str;
      default = [];
    };

    sudoKeys = mkOption {
      description = ''
        Keys pam_ssh_agent_auth accepts for sudo. They grant no login: they
        are written to /etc/ssh/sudo_keys.d, which sshd never reads.
      '';
      type = types.listOf types.str;
      default = import ./sudo-keys.nix;
    };

    port = mkOption {
      description = "SSH port to use.";
      default = 10222;
      type = types.int;
    };

    extraConfig = mkOption {
      description = "Extra config for this host.";
      type = types.str;
      default = "";
    };

    allowedSources = mkOption {
      description = ''
        IPv4 CIDRs allowed to reach SSH directly. Netbird interfaces are
        always allowed, so an empty list makes SSH overlay-only.
      '';
      type = types.listOf types.str;
      default = ["192.168.0.0/24"];
    };
  };

  config = let
    keys =
      lib.optionals cfg.useDefaultKeys (import ./keys.nix) ++ cfg.extraKeys;
    netbirdInterfaces = mapAttrsToList (_: c: c.interface) config.services.netbird.clients;
  in
    mkIf cfg.enable {
      assertions = [
        {
          assertion = (builtins.length keys) > 0;
          message = "SSH client must have at least one authorized key";
        }
        {
          assertion = cfg.allowedSources != [] || netbirdInterfaces != [];
          message = "SSH server is unreachable: allowedSources is empty and no netbird client is configured";
        }
      ];

      # The stock firewall opens ports per interface only, and internet IPv6
      # arrives on the same NIC as the LAN, so direct access is matched on
      # source address instead. IPv6 gets no rule: nothing reaches SSH over it.
      networking.firewall = {
        interfaces = genAttrs netbirdInterfaces (_: {allowedTCPPorts = [cfg.port];});
        extraCommands =
          concatMapStrings (src: ''
            iptables -A nixos-fw -p tcp -s ${src} --dport ${toString cfg.port} -j nixos-fw-accept
          '')
          cfg.allowedSources;
      };

      services.openssh = {
        enable = true;
        openFirewall = false;
        # Only the declared keys in /etc/ssh/authorized_keys.d grant login, so
        # anything running as the user can't plant one that outlives a rebuild.
        authorizedKeysInHomedir = false;
        settings = {
          PasswordAuthentication = false;
          # Otherwise any auth module later added to sshd's PAM stack would
          # reopen password-style login despite PasswordAuthentication.
          KbdInteractiveAuthentication = false;
          PermitRootLogin = lib.mkDefault "no";
          AllowTcpForwarding = lib.mkDefault true;
        };
        inherit (cfg) extraConfig;
        ports = [cfg.port];
        # Only the ML-DSA key, which the hubs pin (host-keys.nix). The default
        # list adds RSA and Ed25519 keys no client verifies; without them a
        # client older than OpenSSH 10.6 can't connect at all.
        hostKeys = [
          {
            path = "/etc/ssh/ssh_host_mldsa44_ed25519_key";
            type = "mldsa44-ed25519";
          }
        ];
      };

      # Make Ghostty terminfo available for incoming SSH sessions. When
      # ghostty itself is in the closure (desktop hosts) the multi-output
      # `.terminfo` reference is free. On headless hosts, referencing it
      # would force a full ghostty rebuild (gtk4, libadwaita, pipewire,
      # gstreamer, zig stack) any time cache.nixos.org doesn't have the
      # current commit — 90+ minutes on aarch64. Compile the vendored
      # terminfo source instead; pulls only ncurses.
      environment.systemPackages = [
        (
          if config.modules.programs.ghostty.enable
          then pkgs.ghostty.terminfo
          else
            pkgs.runCommandLocal "ghostty-terminfo" {
              nativeBuildInputs = [pkgs.ncurses];
            } ''
              mkdir -p $out/share/terminfo
              tic -x -o $out/share/terminfo ${./ghostty.terminfo}
            ''
        )
      ];

      # TODO support multiple users?
      user.openssh.authorizedKeys.keys = keys;

      # Mirrors how nixpkgs writes authorized_keys.d: a root-owned store file,
      # so nothing running as the user can add a key sudo would trust.
      environment.etc."ssh/sudo_keys.d/${config.user.name}" = {
        mode = "0444";
        text = concatStringsSep "\n" cfg.sudoKeys + "\n";
      };

      # nixpkgs' sudo and sudo-rs modules opt their own PAM service in; this
      # only switches pam_ssh_agent_auth on.
      security.pam.sshAgentAuth = {
        enable = true;
        # Hubs forward only their sudo agent, so only its keys are trusted
        # here. Trusting login keys too would let sudo pass for anyone who
        # can reach a forwarded login agent.
        authorizedKeysFiles = ["/etc/ssh/sudo_keys.d/%u"];
      };
    };
}
