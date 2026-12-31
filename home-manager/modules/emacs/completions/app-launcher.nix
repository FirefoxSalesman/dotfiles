{ inputs, self, ... }:

{
  perSystem =
    { pkgs, ... }:
    let
      epkgs = pkgs.emacs.pkgs;
    in
    {
      emacsOverlayAttrs.app-launcher = (
        epkgs.callPackage epkgs.trivialBuild {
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
