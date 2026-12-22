{ self, ... }:

{
  perSystem =
    { pkgs, config, ... }:
    {
      overlayAttrs = { inherit (config.packages) doomer; };
      packages.doomer = pkgs.writeShellScriptBin "doomer" ''
        ${pkgs.sox}/bin/sox "$1" "$1.flac" pitch -500 treble -20 pad 0 3 reverb 80 tempo .8 highpass 1000 lowpass 700 compand 0.3,0.8 0
      '';
    };

  flake.homeModules.media = { pkgs, config, ... }: {
    imports = self.mkKeyedModules [ "stylix" ];
    home.packages = with pkgs; [
      obs-studio
      kdePackages.kdenlive
      audacity
      doomer
    ];
  };
}
