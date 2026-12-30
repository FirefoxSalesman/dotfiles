{ inputs, self, ... }:

{
  perSystem =
    { pkgs, config, ... }:
    let
      epkgs = pkgs.emacs.pkgs;
    in
    {
      emacsOverlayAttrs.app-launcher = config.packages.app-launcher;
      packages.app-launcher = (
        epkgs.callPackage epkgs.trivialBuild rec {
          pname = "app-launcher";
          version = "current";
          src = inputs.app-launcher;
        }
      );
    };

  flake.homeModules.exwm = {
    imports = self.mkKeyedModules [ "vertico" ];
    programs.emacs.init.usePackage.app-launcher = {
      enable = true;
      defer = true;
      command = [ "app-launcher-run-app" ];
    };
  };
}
