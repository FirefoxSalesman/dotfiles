# modules/system-manager.nix (auto-imported by import-tree)
{ lib, flake-parts-lib, inputs, ... }:
{
  options.flake = flake-parts-lib.mkSubmoduleOptions {
    systemConfigs = lib.mkOption {
      type = lib.types.lazyAttrsOf lib.types.raw;
      default = { };
      description = "Instantiated system-manager configurations.";
    };
    systemManagerModules = lib.mkOption {
      type = lib.types.lazyAttrsOf lib.types.deferredModule;
      default = { };
      apply = lib.mapAttrs (_: v: { imports = [ v ]; });
      description = "Reusable system-manager modules.";
    };
  };
}
