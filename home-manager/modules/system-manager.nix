{
  inputs,
  lib,
  flake-parts-lib,
  ...
}:
let
  hosts = [
    "emacs"
    "work"
    "monitors"
  ];
in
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

  config = {
    flake.systemManagerModules.core = {
      nixpkgs.hostPlatform = "x86_64-linux";
      system-manager.allowAnyDistro = true;
    };

    flake.systemConfigs = lib.genAttrs hosts (
      host:
      inputs.system-manager.lib.makeSystemConfig {
        modules = [
          inputs.self.systemManagerModules.core
        ]
        ++ lib.optionals (host == "work") [
          inputs.self.systemManagerModules.docker
        ];
      }
    );

    perSystem = { system, ... }: {
      packages.system-manager = inputs.system-manager.packages.${system}.default;
    };
  };
}
