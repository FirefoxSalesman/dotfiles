{ inputs, self, ... }:
{
  flake = {
    homeModules.emacs-host = {
      targets.genericLinux.gpu.nvidia = {
        enable = true;
        sha256 = "sha256-CqsFGNtTz3PEEtx/MrvIUMqV6DnYkj0N5L/0LByRac4=";
        version = "580.196.07";
      };
      imports = self.mkHomeModules [
        "personalMachine"
        "singleMonitorMachine"
        "voice"
      ];
    };

    systemConfigs.emacs = inputs.system-manager.lib.makeSystemConfig {
      modules = [
        inputs.self.systemManagerModules.main
        { home-manager.users.holschcc.imports = self.mkHomeModules [ "emacs-host" ]; }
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
      overlays = self.systemOverlays;
    };
  };
}
