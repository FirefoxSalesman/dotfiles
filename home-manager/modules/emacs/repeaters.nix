{ inputs, ... }:
{
  perSystem =
    { pkgs, ... }:
    let
      epkgs = pkgs.emacs.pkgs;
    in
    {
      emacsOverlayAttrs.repeaters = (
        epkgs.callPackage epkgs.trivialBuild rec {
          pname = "repeaters";
          version = "current";
          src = inputs.repeaters;
        }
      );
    };

  flake.homeModules.emacs.programs.emacs = {
    extraPackages = epkgs: [ epkgs.repeaters ];
    init = {
      prelude = ''
        (use-package
         repeaters
         :demand t)
        
        (use-package
         repeat
         :config (repeat-mode)
         :general-config ("H-z" 'repeat))
      '';
      usePackage.evil-collection.setopt.evil-collection-unimpaired-want-repeat-mode-integration = true;
    };
  };
}
