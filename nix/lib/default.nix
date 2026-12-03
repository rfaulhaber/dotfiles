{
  inputs,
  lib,
  ...
}: let
  inherit (lib) mkOption types mkEnableOption;
  nixos = import ./nixos.nix {inherit inputs lib;};
in
  nixos
  // import ./temporary-overlay.nix
  // {
    mkOpt = type: default: mkOption {inherit type default;};

    mkOptDesc = type: default: description:
      mkOption {inherit type default description;};

    writeNushellScriptBin = pkgs: name: text:
      pkgs.writeScriptBin name ''
        #!${pkgs.nushell}/bin/nu

        ${text}
      '';

    # Options shared between the linux (systemd) and darwin (launchd)
    # random-wallpaper modules. `interval` lives on each module because the
    # platforms accept different shapes (systemd timespan string vs. seconds).
    wallpaperCommonOptions = home: {
      enable = mkEnableOption "random wallpaper service";

      poolDir = mkOption {
        type = types.str;
        default = "${home}/.local/share/random-wallpaper/pool";
        description = ''
          Directory of images the service rotates through. Fill it from
          unsplash.com by hand, or with `random-wallpaper seed`.
        '';
      };

      perDisplay = mkOption {
        type = types.bool;
        default = false;
        description = ''
          When enabled, show a separate wallpaper on each connected display.
          Otherwise the same wallpaper is shown on every display.
        '';
      };
    };
  }
