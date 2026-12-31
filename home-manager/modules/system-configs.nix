{ inputs, ... }:
let
  homeForHost = host: {
    home-manager.users.holschcc = {
      imports = [
        inputs.self.homeModules.main
        inputs.self.homeModules."${host}-host"
      ];
    };
  };

  systemOverlays = [
    inputs.emacs-overlay.overlay
    inputs.emacs-init.overlay
    inputs.nur.overlays.default
    inputs.self.overlays.default
    # inputs.ewm.overlays.default
  ];
in
{
  flake.systemManagerModules.main = {
    imports = with inputs.self.systemManagerModules; [
      keyboard
      ollama
      extraPackages
      slock
      home
    ];
    nixpkgs.hostPlatform = "x86_64-linux";
    nixpkgs.config = {
      problems.handlers.posthog.broken = "warn"; # or "ignore"
      allowUnfree = true;
      nvidia.acceptLicense = true;
      permittedInsecurePackages = [
        "qutebrowser-3.7.0"
      ];
    };
    system-manager.allowAnyDistro = true;
  };

  flake.systemManagerModules.home = {
    imports = [ inputs.home-manager.nixosModules.home-manager ];
    home-manager = {
      useGlobalPkgs = true;
      useUserPackages = false;
      enableLegacyProfileManagement = true;
    };

    # Shadow entry for the host account. Home Manager reads name, home, and
    # uid from here; userborn ignores disabled users, so Arch keeps owning
    # the real account.
    users.users.holschcc = {
      enable = false;
      isNormalUser = true;
      uid = 1000;
      home = "/home/holschcc";
      group = "users";
    };

    # Activation needs the host's nix-env (and systemctl) from /usr/bin.
    systemd.services.home-manager-holschcc.path = [ "/usr" ];
  };

  flake.systemConfigs = {
    "emacs" = inputs.system-manager.lib.makeSystemConfig {
      modules = [
        inputs.self.systemManagerModules.main
        (homeForHost "emacs")
        (
          { config, ... }:
          {
            systemd.tmpfiles.packages = [
              config.home-manager.users.holschcc.targets.genericLinux.gpu.setupPackage
            ];
            hosts.keyboardName = "pci-0000:00:14.0-usbv2-0:1:1.0-event-kbd";
          }
        )
      ];
      overlays = systemOverlays;
    };
    "monitors" = inputs.system-manager.lib.makeSystemConfig {
      modules = [
        inputs.self.systemManagerModules.main
        (homeForHost "monitors")
      ];
      overlays = systemOverlays;
    };
    "work" = inputs.system-manager.lib.makeSystemConfig {
      modules = [
        inputs.self.systemManagerModules.main
        inputs.self.systemManagerModules.docker
        (homeForHost "work")
      ];
      overlays = systemOverlays;
    };
  };

  perSystem = { system, ... }: {
    packages.system-manager = inputs.system-manager.packages.${system}.default;
  };
}
