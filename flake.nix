# this flake has gotten rather unwieldy and I need to refactor it severely
# a couple of improvements I need to make are:
# - refactor modules to not depend on pkgs
# - refactor configurations to be platform independent
# - refactor to allow the same host to be built for different targets, e.g. hyperion on a vm
# - allow the flake itself to be more command-based, e.g. "build a vm image of hyperion"
{
  description = "My Nix system configurations.";

  inputs = {
    nixpkgs.url = "github:nixos/nixpkgs/nixos-unstable";
    home-manager = {
      url = "github:nix-community/home-manager";
      inputs.nixpkgs.follows = "nixpkgs";
    };
    deploy-rs = {
      url = "github:serokell/deploy-rs";
      inputs.nixpkgs.follows = "nixpkgs";
    };
    nixos-hardware.url = "github:NixOS/nixos-hardware/master";
    nix-darwin = {
      url = "github:LnL7/nix-darwin";
      inputs.nixpkgs.follows = "nixpkgs";
    };

    emacs-overlay.url = "github:nix-community/emacs-overlay";

    # nixpkgs' claude-code is a vendored binary manifest that lags upstream by
    # several releases. This flake's CI tracks the `latest` channel daily, so a
    # routine `nix flake update` pulls the newest Claude Code for free.
    claude-code = {
      url = "github:sadjow/claude-code-nix";
      inputs.nixpkgs.follows = "nixpkgs";
    };

    # Not in nixpkgs. Deliberately keeps its own nixpkgs: the flake bakes
    # fixed-output hashes for its bun dependency trees (its own and the bundled
    # OpenCode CLI's), which only hold for the bun in that pin. Upstream
    # re-bakes them in a follow-up bot PR, so main fails with a hash mismatch
    # in openchamber-bun-deps between a bun.lock change and that merge.
    #
    # Pinned because main is broken that way as of 2026-10-26 (0056bf6). This
    # rev is the head of the re-bake PR, openchamber/openchamber#5618: main
    # plus the fixed hashes. Unpin once it merges, or once #5601 (which drops
    # the baked hashes entirely) does.
    openchamber.url = "github:openchamber/openchamber/3033a27ac5e398997f775c873505b86766c2d4e5";

    # Claude Code plugin sources. nix/modules/programs/claude links these into
    # ~/.claude/skills as skills-dir plugins instead of letting Claude Code's
    # marketplace fetcher manage them, so their versions are pinned here.
    claude-plugins-official = {
      url = "github:anthropics/claude-plugins-official";
      flake = false;
    };
    superpowers = {
      url = "github:obra/superpowers";
      flake = false;
    };
    oaustegard-claude-skills = {
      url = "github:oaustegard/claude-skills";
      flake = false;
    };

    # TODO consider using stylix
    # currently, a wallpaper is required with stylix. this is problematic
    # because I do not need to set a wallpaper in my config
    base16.url = "github:SenchoPens/base16.nix";
    tt-schemes = {
      url = "github:tinted-theming/schemes";
      flake = false;
    };
    nix-doom-emacs-unstraightened = {
      url = "github:marienz/nix-doom-emacs-unstraightened";
      inputs.nixpkgs.follows = "";
    };
    niri = {
      url = "github:YaLTeR/niri";
      inputs.nixpkgs.follows = "nixpkgs";
    };
    niri-flake = {
      url = "github:epireyn/niri-flake";
      inputs.nixpkgs.follows = "nixpkgs";
    };
    noctalia = {
      url = "github:noctalia-dev/noctalia";
      inputs.nixpkgs.follows = "nixpkgs";
    };
    # Independent project from noctalia proper: its own compositor and greetd
    # client, sharing only a palette file convention with the shell.
    noctalia-greeter = {
      url = "github:noctalia-dev/noctalia-greeter";
      inputs.nixpkgs.follows = "nixpkgs";
    };
    # I use flake-parts to ensure I can use my flake across platforms, although I probably shouldn't
    flake-parts.url = "github:hercules-ci/flake-parts";
    git-hooks = {
      url = "github:cachix/git-hooks.nix";
      inputs.nixpkgs.follows = "nixpkgs";
    };
    disko = {
      url = "github:nix-community/disko/latest";
      inputs.nixpkgs.follows = "nixpkgs";
    };
    nixos-raspberrypi.url = "github:nvmd/nixos-raspberrypi";
    # so that we can use the pipeline operator lol

    nil.url = "github:oxalica/nil/main";

    # determinate.url = "https://flakehub.com/f/DeterminateSystems/determinate/*";
    # temprorarily pinning determinate nix so that aarch64-linux hosts can build
    determinate.url = "https://flakehub.com/f/DeterminateSystems/determinate/=3.21.8";
    sops-nix = {
      url = "github:Mic92/sops-nix";
      inputs.nixpkgs.follows = "nixpkgs";
    };
    rz.url = "github:rfaulhaber/rz";
    archivr = {
      url = "github:rfaulhaber/archivr";
      inputs.nixpkgs.follows = "nixpkgs";
      inputs.flake-parts.follows = "flake-parts";
    };
    ghostel = {
      url = "github:rfaulhaber/ghostel-flake";
      inputs.nixpkgs.follows = "nixpkgs";
    };
  };

  outputs = inputs @ {
    self,
    deploy-rs,
    flake-parts,
    nixos-raspberrypi,
    ...
  }:
    flake-parts.lib.mkFlake {inherit inputs;} ({...}: {
      imports = [inputs.git-hooks.flakeModule];
      flake = let
        lib = inputs.nixpkgs.lib.extend (self: _super: {
          my = import ./nix/lib {
            inherit inputs;
            lib = self;
          };
        });

        # deploy-rs's lib with nixpkgs' deploy-rs package swapped in, the
        # pattern its README recommends. The flake's own package builds from
        # its source, so no binary cache holds it and each nixpkgs bump means
        # compiling it again — for the Pis, under binfmt emulation. Hydra
        # builds nixpkgs' copy, so deploys fetch it from cache.nixos.org. The
        # deploy CLI below comes from the same package, keeping it in lockstep
        # with the activate binary it drives on the remote.
        deployLib = lib.genAttrs ["x86_64-linux" "aarch64-linux"] (system: let
          pkgs = inputs.nixpkgs.legacyPackages.${system};
        in
          (pkgs.appendOverlays [
            deploy-rs.overlays.default
            (_final: prev: {
              deploy-rs = {
                inherit (pkgs) deploy-rs;
                inherit (prev.deploy-rs) lib;
              };
            })
          ]).deploy-rs.lib);
      in {
        # overlays = mapModules ./nix/overlays import;
        # these are the actual system configurations
        # any particular system can be build with nixos-rebuild of course, but also:
        # nix build .#nixosConfigurations.<hostname>.config.system.build.toplevel
        # TODO utilize top-level nixosModules
        # TODO a nixos configuration should be a combination of a modules configuration and a hardware configuration
        nixosConfigurations = let
          mkHost = lib.my.mkNixOSHost;
        in {
          hyperion =
            mkHost ./nix/hosts/hyperion/configuration.nix {
            };
          atlas = mkHost ./nix/hosts/atlas/configuration.nix {
            overlays = [(import ./nix/overlays/smartctl_exporter_20261205)];
          };
          janus = mkHost ./nix/hosts/janus/configuration.nix {};
          pallas = mkHost ./nix/hosts/pallas/configuration.nix {
            overlays = [(import ./nix/overlays/flashrom_20260903.nix)];
          };
          hecate = mkHost ./nix/hosts/hecate/configuration.nix {};
          vulcan = mkHost ./nix/hosts/vulcan/configuration.nix {};
          # prometheus uses the stock nixpkgs-unstable channel (via mkHost) and
          # pulls the Pi 5 kernel/firmware/overlays from nixos-raspberrypi. Going
          # through nixos-raspberrypi.lib.nixosSystem would re-pin nixpkgs to the
          # flake's 25.11 and break modules written against unstable (e.g. nix-cache).
          prometheus = mkHost ./nix/hosts/prometheus/configuration.nix {
            overlays = [(import ./nix/overlays/flashrom_20260903.nix)];
            specialArgs = {
              inherit (inputs) nixos-raspberrypi;
            };
          };
        };
        darwinConfigurations = {
          eos = lib.my.mkDarwinHost ./nix/hosts/eos/configuration.nix {};
        };
        deploy = {
          sshUser = "ryan";
          autoRollback = true;
          magicRollback = true;
          # deploy-rs leaves activation itself unbounded but gives confirmation
          # only 30s, so a slow-but-correct activation gets rolled back. The OCI
          # hosts pass that easily whenever a nixpkgs bump restarts every
          # container at once, and Pi-hole hosts drop the DNS that confirmation
          # needs to resolve. 120s clears both without hiding a genuine hang.
          confirmTimeout = 120;
          nodes = {
            # run with: nix run '.#deploy-rs' '.#atlas'
            atlas = {
              hostname = "atlas";
              profiles.system = {
                user = "root";
                path =
                  deployLib.x86_64-linux.activate.nixos
                  self.nixosConfigurations.atlas;
              };
            };
            pallas = {
              hostname = "pallas";
              profiles.system = {
                user = "root";
                fastConnection = true;
                path =
                  deployLib.aarch64-linux.activate.nixos
                  self.nixosConfigurations.pallas;
              };
            };
            hecate = {
              hostname = "hecate";
              profiles.system = {
                user = "root";
                fastConnection = true;
                path =
                  deployLib.aarch64-linux.activate.nixos
                  self.nixosConfigurations.hecate;
              };
            };
            janus = {
              hostname = "janus";
              profiles.system = {
                user = "root";
                path =
                  deployLib.x86_64-linux.activate.nixos
                  self.nixosConfigurations.janus;
              };
            };
            vulcan = {
              hostname = "vulcan";
              profiles.system = {
                user = "root";
                path =
                  deployLib.x86_64-linux.activate.nixos
                  self.nixosConfigurations.vulcan;
              };
            };
            prometheus = {
              hostname = "prometheus";
              profiles.system = {
                user = "root";
                fastConnection = true;
                path =
                  deployLib.aarch64-linux.activate.nixos
                  self.nixosConfigurations.prometheus;
              };
            };
          };
        };

        # deploy-rs's deployChecks embeds EVERY node's toplevel as a build
        # input regardless of the check's own system — the ${system} only
        # picks which platform builds the check derivation. Handing it the
        # unfiltered deploy spec would make `nix flake check` cross-build the
        # other architecture's hosts (and on eos, every Linux host), so each
        # system gets a copy of the spec scoped to its own nodes. The systems
        # are listed literally rather than taken from top.config.systems:
        # aarch64-darwin has no deploy nodes and must not get a checks entry.
        checks = lib.genAttrs ["x86_64-linux" "aarch64-linux"] (
          system:
            deployLib.${system}.deployChecks (self.deploy
              // {
                nodes =
                  lib.filterAttrs
                  (_: node: node.profiles.system.path.system == system)
                  self.deploy.nodes;
              })
        );

        packages.x86_64-linux = {
          rpi3-installer =
            (inputs.nixpkgs.lib.nixosSystem {
              system = "aarch64-linux";
              modules = [./nix/images/rpi3-installer.nix];
              specialArgs = {inherit inputs;};
            }).config.system.build.sdImage;
          rpi5-installer =
            (inputs.nixpkgs.lib.nixosSystem {
              system = "aarch64-linux";
              modules = [./nix/images/rpi5-installer.nix];
              specialArgs = {
                inherit inputs;
                inherit (inputs) nixos-raspberrypi;
              };
            }).config.system.build.sdImage;
          x86_64-installer =
            (inputs.nixpkgs.lib.nixosSystem {
              system = "x86_64-linux";
              modules = [./nix/images/x86_64-installer.nix];
            }).config.system.build.isoImage;
          # Flashable SD image of the prometheus host. Same NixOS configuration
          # as `nixosConfigurations.prometheus`, so deploy-rs can switch the
          # running system to a freshly built toplevel afterwards.
          prometheus-sd-image = self.nixosConfigurations.prometheus.config.system.build.sdImage;
        };
      };
      systems = ["x86_64-linux" "aarch64-darwin"];
      perSystem = {
        config,
        pkgs,
        inputs',
        system,
        ...
      }: let
        # Hosts report temporary overlays through `warnings`. perSystem has no
        # equivalent, so the report rides on the devShell, the output that
        # pulls in the overlaid packages.
        warnTemporaryOverlays = value:
          pkgs.lib.foldr pkgs.lib.warn value
          ((import ./nix/lib/temporary-overlay.nix).temporaryOverlayWarnings pkgs);

        # deploy-rs runs `nix flake check` before deploying, which evaluates
        # every host, so one broken host blocks deploying any other. CI already
        # builds every host, so this skips the check by default; run
        # `nix flake check` by hand to get it back. deploy-rs rejects a
        # repeated --skip-checks, so one the caller already passed (alone or
        # bundled, as in -ds) is left to stand on its own.
        deployCli = let
          deploy = pkgs.lib.getExe' pkgs.deploy-rs "deploy";
        in
          pkgs.writeShellApplication {
            name = "deploy";
            text = ''
              for arg in "$@"; do
                [[ $arg == -- ]] && break
                if [[ $arg == --skip-checks || $arg =~ ^-[[:alpha:]]*s[[:alpha:]]*$ ]]; then
                  exec ${deploy} "$@"
                fi
              done
              exec ${deploy} --skip-checks "$@"
            '';
          };
      in {
        _module.args.pkgs = import inputs.nixpkgs {
          inherit system;
        };
        formatter = pkgs.alejandra;

        apps = {
          # I re-export deploy-rs due to an issue with running `nix flake github:serokell/deploy-rs ...`
          # per a conversation I had here: https://github.com/serokell/deploy-rs/issues/155
          deploy-rs = {
            type = "app";
            program = pkgs.lib.getExe deployCli;
          };
        };
        packages.generated-configs = import ./nix/generated {
          inherit pkgs inputs;
          inherit (pkgs) lib;
        };

        pre-commit.settings.hooks = {
          alejandra.enable = true;
          deadnix.enable = true;
          statix.enable = true;
        };

        devShells.default = warnTemporaryOverlays (pkgs.mkShell {
          packages = with pkgs;
            [
              deployCli
              inputs'.nil.packages.default
              inputs'.sops-nix.packages.default
              codegraph
              dix
              rage
              skopeo
              sops
            ]
            ++ [
              # for running hooks by hand (`pre-commit run --all-files`);
              # the installed git hook pins its own store path and doesn't need this
              config.pre-commit.settings.package
            ]
            ++ pkgs.lib.optionals pkgs.stdenv.hostPlatform.isDarwin [
              inputs'.nix-darwin.packages.default
            ];
          shellHook = config.pre-commit.installationScript;
        });
      };
    });
}
