{
  config,
  lib,
  ...
}:
# NOTE: might be worth looking into some of the advanced Nix options:
# https://search.nixos.org/options?channel=unstable&from=0&size=50&sort=relevance&type=packages&query=syncthing
with lib;
let
  cfg = config.modules.services.syncthing;
in {
  options.modules.services.syncthing = {
    enable = mkEnableOption false;

    lanInterface = mkOption {
      type = types.nullOr types.str;
      default = null;
      example = "enp5s0";
      description = ''
        Interface on which LAN peers may connect to Syncthing. Without it,
        peers that can't be dialed directly, such as one in a container, are
        reached through a public relay.
      '';
    };
  };

  config = mkIf cfg.enable {
    home.services.syncthing.enable = true;

    networking.firewall.interfaces = mkIf (cfg.lanInterface != null) {
      ${cfg.lanInterface} = {
        allowedTCPPorts = [22000];
        allowedUDPPorts = [22000];
      };
    };
  };
}
