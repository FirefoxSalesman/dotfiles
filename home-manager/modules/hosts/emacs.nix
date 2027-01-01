{ self, ... }:
let
  host = self.factory.host {
    name = "emacs";
    features = [
      "personalMachine"
      "singleMonitorMachine"
      "voice"
    ];
    home = {
      targets.genericLinux.gpu.nvidia = {
        enable = true;
        sha256 = "sha256-CqsFGNtTz3PEEtx/MrvIUMqV6DnYkj0N5L/0LByRac4=";
        version = "580.196.07";
      };
    };
    systemModules = [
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
  };
in
{
  flake.homeModules.emacs-host = host.homeModules.emacs-host;
  flake.systemConfigs.emacs = host.systemConfigs.emacs;
}
