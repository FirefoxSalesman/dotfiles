{
  lib,
  flake-parts-lib,
  inputs,
  ...
}:

{
  options.perSystem = flake-parts-lib.mkPerSystemOption {
    options.emacsOverlayAttrs = lib.mkOption {
      type = lib.types.lazyAttrsOf lib.types.raw;
      default = { };
      description = "Emacs packages to add via emacsPackagesFor.overrideScope.";
    };
  };

  config = {
    perSystem = { pkgs, config, ... }: {
      overlayAttrs.emacsPackagesFor =
        emacs: (pkgs.emacsPackagesFor emacs).overrideScope (_nfinal: _nprev: config.emacsOverlayAttrs);
    };

    flake =
      let
        system = "x86_64-linux";
      in
      {
        pkgs-stable = import inputs.nixpkgs-stable {
          inherit system;
          config = {
            allowUnfree = true;
            nvidia.acceptLicense = true;
            permittedInsecurePackages = [
              "qutebrowser-3.7.0"
            ];
          };
        };
      };
  };
}
