# Scalpel: Path of Exile 1/2 overlay (price check, filter editing, regex).
# https://github.com/scalpelpoe/scalpel
{self, ...}: {
  flake.modules.homeManager.scalpel = {pkgs, ...}: let
    pname = "scalpel";
    version = "1.1.0";

    src = pkgs.fetchurl {
      url = "https://github.com/scalpelpoe/scalpel/releases/download/v${version}/Scalpel.AppImage";
      hash = "sha256-YGPz65vTc46JwBgnNdvSsA76tuiQdBaCjq5hl7tnm3g=";
    };

    appimageContents = pkgs.appimageTools.extractType2 {inherit pname version src;};
  in {
    home.packages = [
      (pkgs.appimageTools.wrapType2 {
        inherit pname version src;

        # Its overlay (electron-overlay-window) and global hotkeys (uiohook) are X11-only:
        # --ozone-platform=x11 runs it under XWayland so it can track the game's XWayland window.
        # --enable-transparent-visuals --disable-gpu: Electron+NVIDIA renders transparent windows
        # solid black with GPU compositing on.
        extraInstallCommands = ''
          install -Dm444 ${appimageContents}/scalpel.desktop $out/share/applications/scalpel.desktop
          install -Dm444 ${appimageContents}/usr/share/icons/hicolor/256x256/apps/scalpel.png \
            $out/share/icons/hicolor/256x256/apps/scalpel.png
          substituteInPlace $out/share/applications/scalpel.desktop \
            --replace-fail 'Exec=AppRun --no-sandbox %U' 'Exec=scalpel --no-sandbox --ozone-platform=x11 --enable-transparent-visuals --disable-gpu %U'
        '';
      })
    ];
  };

  flake.modules.nixos.scalpel = {
    home-manager.sharedModules = [
      self.modules.homeManager.scalpel
    ];
  };
}
