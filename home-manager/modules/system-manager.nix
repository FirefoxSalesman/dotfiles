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
    flake.systemManagerModules.main = {
      imports = with inputs.self.systemManagerModules; [
        keyboard
        ollama
        extraPackages
        slock
      ];
      nixpkgs.hostPlatform = "x86_64-linux";
      system-manager.allowAnyDistro = true;
    };

    flake.systemConfigs = {
      "emacs" = inputs.system-manager.lib.makeSystemConfig {
        modules = [
          inputs.self.systemManagerModules.main
          {
            systemd.tmpfiles.packages = [
              inputs.self.homeConfigurations."holschcc@emacs".config.targets.genericLinux.gpu.setupPackage
            ];
            hosts.keyboardName = "pci-0000:00:14.0-usbv2-0:1:1.0-event-kbd";
          }
        ];
        overlays = [ inputs.self.overlays.default ];
      };
      "monitors" = inputs.system-manager.lib.makeSystemConfig {
        modules = [ inputs.self.systemManagerModules.main ];
        overlays = [ inputs.self.overlays.default ];
      };
      "work" = inputs.system-manager.lib.makeSystemConfig {
        modules = [
          inputs.self.systemManagerModules.main
          inputs.self.systemManagerModules.docker
        ];
        overlays = [ inputs.self.overlays.default ];
      };
    };

    perSystem = { system, ... }: {
      packages.system-manager = inputs.system-manager.packages.${system}.default;
    };
  };
}
