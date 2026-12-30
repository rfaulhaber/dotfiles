{
  config,
  lib,
  isLinux,
  isDarwin,
  ...
}: let
  cfg = config.modules.nix;

  users = ["root" config.user.name];

  experimentalFeatures =
    ["nix-command" "flakes" "pipe-operators" "ca-derivations"]
    ++ lib.optional cfg.bigHost "parallel-eval";

  # One union list for every build host, deliberately coarse: any of them may
  # build any host's closure (hyperion for deploys, the CI runners for
  # whole-fleet fan-outs), and per-host precision is exactly the copy-paste
  # drift this replaces. Two refinements: a host drops its own harmonia, since
  # querying your own store over HTTP is a pure wasted roundtrip, and darwin
  # drops the caches that only ever hold Linux store paths. Store paths embed
  # the platform, so those can never hit there; the harmonias only serve what
  # the Linux-only CI matrix built, and unreachable .lan names cost every nix
  # invocation its download retries whenever eos is off the LAN. Their keys
  # stay trusted, which on its own makes Nix query nothing.
  linuxOnlySubstituters = [
    "https://nixos-raspberrypi.cachix.org"
    "https://niri.cachix.org"
    "http://vulcan.lan:4965"
    "http://prometheus.lan:4965"
  ];

  # eos's own paths, which no public cache serves: build-and-cache.yml builds
  # them on a GitHub-hosted macOS runner and publishes them to a static cache
  # on vulcan (nix/hosts/vulcan/eos-cache.nix). Addressed by its netbird name
  # so it resolves off the LAN too; priority 50 ranks it behind the public
  # caches, which serve the rest of the closure.
  darwinOnlySubstituters = [
    "http://vulcan.netbird.selfhosted:4966?priority=50"
  ];

  gcOptions = "--delete-older-than 7d";

  substituters =
    lib.filter
    (s: !(lib.hasInfix config.networking.hostName s))
    (
      [
        "https://install.determinate.systems"
        "https://nix-community.cachix.org"
        # The llm-agents flake (T3 Code)
        "https://cache.numtide.com"
      ]
      ++ lib.optionals isLinux linuxOnlySubstituters
      ++ lib.optionals isDarwin darwinOnlySubstituters
    );

  trustedPublicKeys =
    [
      "cache.flakehub.com-3:hJuILl5sVK4iKm86JzgdXW12Y2Hwd5G07qKtHTOcDCM="
      "nix-community.cachix.org-1:mB9FSh9qf2dCimDSUo8Zy7bkq5CX+/rkCWyvRCYg3Fs="
      "niks3.numtide.com-1:DTx8wZduET09hRmMtKdQDxNNthLQETkc/yaX7M4qK0g="
      "nixos-raspberrypi.cachix.org-1:4iMO9LXa8BqhU+Rpg6LQKiGa2lsNh/j2oiYLNOQ5sPI="
      "niri.cachix.org-1:Wv0OmO7PsuocRKzfDoJ3mulSl7Z6oezYhGhR+3W2964="
      "vulcan.lan-2:PjPuwuwj0doS/q0fZzCMWnkIzq2PGiIih0nCahtV/zI="
      "prometheus.lan-2:PFueVSEIEiCzuoENanN0w921K31Or/zHpVzDJ3dbt34="
    ]
    # Held only by the macOS CI job (the EOS_CACHE_SIGNING_KEY secret), so only
    # the hosts that consume that cache trust it.
    ++ lib.optional isDarwin "eos-cache-1:eNATs75Xgdj/4nlBKdhaDwJANYSnqzPP63Lu2v6PBPQ=";

  # Platform-neutral baseline. The two branches below differ only in how they
  # reach the daemon and in the key spelling for the append-style settings.
  baseSettings =
    {
      trusted-users = users;
      allowed-users = users;
      auto-optimise-store = true;
      # 1GB for high-memory systems, 100MB for others (Raspberry Pis, etc.)
      download-buffer-size =
        if cfg.bigHost
        then 1000000000 # 1GB
        else 104857600; # 100MB
    }
    // lib.optionalAttrs cfg.bigHost {
      # Multi-threaded evaluation, a Determinate Nix-only setting; 0 = all
      # cores (capped at 32). Kept off the Pis (not enough RAM) and janus
      # (stock Nix, which would warn on the unknown setting).
      eval-cores = 0;
    };
in {
  options.modules.nix = {
    bigHost = lib.mkOption {
      description = ''
        Host has the RAM and cores to spend on bigger download buffers and
        multi-threaded evaluation.
      '';
      type = lib.types.bool;
      default = false;
    };
    substituters.enable = lib.mkOption {
      description = ''
        Wire the shared substituter baseline. Only hosts that build closures
        need it — hyperion builds deploys, vulcan and prometheus build the CI
        fan-outs, eos builds its own darwin generations; deploy targets receive
        closures over SSH and never substitute.
      '';
      type = lib.types.bool;
      default = false;
    };
  };

  config =
    {
      # The generated NixOS manual builds an options.json that embeds custom
      # modules' declaration paths — i.e. the flake `-source` store path — "without
      # a proper context". That leaks a fetch-method-dependent path into every
      # host's toplevel, making it non-reproducible and unsharable via the binary
      # cache. Dropping the manual removes the leak and trims the closure.
      # optionalAttrs (not mkIf): documentation.nixos doesn't exist on Darwin, so
      # the key must be absent there rather than merely disabled.
      documentation = lib.optionalAttrs isLinux {
        nixos.enable = false;
      };

      nix =
        {
          gc = lib.mkIf (config.nix.enable || isLinux) ({
              automatic = true;
              options = gcOptions;
            }
            // lib.optionalAttrs isLinux {
              dates = "weekly";
            });
        }
        // lib.optionalAttrs isLinux {
          settings =
            baseSettings
            // {
              experimental-features = experimentalFeatures;
            }
            // lib.optionalAttrs cfg.substituters.enable {
              inherit substituters;
              trusted-public-keys = trustedPublicKeys;
            };
        };
    }
    // lib.optionalAttrs isDarwin {
      # Determinate's installer owns /etc/nix/nix.conf on macOS and its module
      # forces nix.enable = false, which gates away nix-darwin's writer for that
      # file. nix.settings therefore still *evaluates* — it just reaches nothing,
      # silently and without a warning. Anything the daemon must honour has to
      # travel through nix.custom.conf instead.
      determinateNix.customSettings =
        baseSettings
        // {
          # extra-: nix.custom.conf is !include'd above the managed nix.conf's
          # own extra- lines, so these accumulate with its nix-command/flakes
          # and flakehub entries rather than being replaced by them.
          extra-experimental-features = experimentalFeatures;
        }
        // lib.optionalAttrs cfg.substituters.enable {
          extra-substituters = substituters;
          extra-trusted-public-keys = trustedPublicKeys;
        };

      # Stands in for nix.gc, which nix-darwin refuses without nix.enable;
      # reusing its label keeps the two mutually exclusive. Determinate Nixd's
      # own collector reclaims only unreachable paths, when the disk runs low,
      # and never expires a generation, so on its own every system generation
      # stays rooted and it ends up re-sweeping /nix/store/.links every couple
      # of minutes without freeing anything.
      launchd.daemons.nix-gc = lib.mkIf (!config.nix.enable) {
        serviceConfig = {
          ProgramArguments =
            ["/nix/var/nix/profiles/default/bin/nix-collect-garbage"]
            ++ lib.splitString " " gcOptions;
          StartCalendarInterval = [
            {
              Weekday = 7;
              Hour = 3;
              Minute = 15;
            }
          ];
          RunAtLoad = false;
          ProcessType = "Background";
          LowPriorityIO = true;
        };
      };
    };
}
