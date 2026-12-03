{
  config,
  lib,
  pkgs,
  ...
}: let
  inherit (lib) mkIf mkOption types optional;
  cfg = config.modules.darwin.random-wallpaper;
  scriptPath =
    builtins.readFile "${config.dotfiles.binDir}/random-wallpaper.nu"
    |> lib.my.writeNushellScriptBin pkgs "random-wallpaper";
in {
  options.modules.darwin.random-wallpaper =
    lib.my.wallpaperCommonOptions config.user.home
    // {
      interval = mkOption {
        type = types.int;
        description = "Interval in seconds between wallpaper changes.";
        default = 1800; # 30 minutes
      };
    };

  config = mkIf cfg.enable {
    # On PATH for `random-wallpaper seed`, which is run by hand.
    user.packages = [scriptPath];

    launchd.user.agents.random-wallpaper = let
      perDisplayArgs = optional cfg.perDisplay "--per-display";
    in {
      serviceConfig = {
        Label = "com.user.random-wallpaper";
        ProgramArguments =
          [
            "${scriptPath}/bin/random-wallpaper"
            "--desktop"
            "darwin"
            "--pool-dir"
            cfg.poolDir
          ]
          ++ perDisplayArgs;
        StartInterval = cfg.interval;
        RunAtLoad = true;
        StandardOutPath = "/tmp/random-wallpaper.log";
        StandardErrorPath = "/tmp/random-wallpaper.err";
      };
    };
  };
}
