{
  config,
  lib,
  pkgs,
  inputs,
  ...
}: let
  cfg = config.modules.programs.iota;
in {
  options.modules.programs.iota = {
    enable = lib.mkEnableOption "iota, a text editor with a Rust core and a Lua runtime";

    package = lib.mkOption {
      type = lib.types.package;
      default = inputs.iota.packages.${pkgs.stdenv.hostPlatform.system}.default;
      defaultText = lib.literalExpression "inputs.iota.packages.\${system}.default";
      description = "The iota package.";
    };
  };

  config = lib.mkIf cfg.enable {
    user.packages = [cfg.package];

    # Linked as a whole directory: iota puts it on Lua's `require` path, so
    # init.lua can be split into modules beside it. Sessions and journals go to
    # $XDG_STATE_HOME/iota, so nothing needs to write here.
    home.configFile.iota.source = ../../../../config/iota;
  };
}
