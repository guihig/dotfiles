{self, ...}: {
  flake-file.inputs = {
    tsm-app = {
      url = "github:exceptionptr/tsm-app-linux";
      inputs.nixpkgs.follows = "nixpkgs";
    };
  };

  flake.modules.homeManager.gamers = {pkgs, ...}: let
    # Its desktop file runs /usr/bin/tsm-app, which NixOS doesn't have: point it at the package.
    tsm-app = self.inputs.tsm-app.packages.${pkgs.stdenv.hostPlatform.system}.tsm-app.overrideAttrs (old: {
      postFixup =
        (old.postFixup or "")
        + ''
          substituteInPlace $out/share/applications/tsm-app.desktop \
            --replace-fail /usr/bin/tsm-app $out/bin/tsm-app
        '';
    });

    # Lutris pre-launch script for Battle.net (System options → Pre-launch script):
    # starts the TSM app unless it is already running, in a clean environment
    # (Lutris and Proton set their own libraries).
    tsm-app-start = pkgs.writeShellScriptBin "tsm-app-start" ''
      ${pkgs.procps}/bin/pgrep -f '/bin/\.tsm-app-wrapped' >/dev/null && exit 0
      env -u LD_LIBRARY_PATH -u LD_PRELOAD -u PYTHONPATH -u PYTHONHOME \
        ${pkgs.util-linux}/bin/setsid -f ${tsm-app}/bin/tsm-app >/dev/null 2>&1 </dev/null
      exit 0
    '';
  in {
    home.packages = with pkgs; [
      tsm-app
      tsm-app-start
      wineWow64Packages.stable
      protonplus
      winetricks
      unstable.wowup-cf
      (lutris.override {
        extraPkgs = pkgs: [
          # List package dependencies here
        ];
      })
    ];
  };

  flake.modules.nixos.gamers = {pkgs, ...}: {
    home-manager.sharedModules = [
      self.modules.homeManager.gamers
    ];

    programs.gamescope = {
      enable = true;
      # https://github.com/ValveSoftware/gamescope/issues/1924#issuecomment-3725667842
      package = pkgs.gamescope.overrideAttrs (_: {
        NIX_CFLAGS_COMPILE = ["-fno-fast-math"];
      });
    };

    # Steam Usage:
    #  env -u LD_PRELOAD gamescope -W 1920 -H 1080 -w 1920 -h 1080 -f --force-grab-cursor -- env LD_PRELOAD="$LD_PRELOAD" %command%
    programs.steam = {
      enable = true;
      extraCompatPackages = [
        pkgs.proton-ge-bin
      ];
    };
  };
}
