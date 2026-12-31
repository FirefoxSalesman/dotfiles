{ inputs, self, ... }:
{
  flake = {
    homeModules.monitors-host = {
      imports = self.mkHomeModules [ "personalMachine" ];
      hosts = {
        xrandr-command = ''
          xrandr --output DP-4 --primary --mode 1920x1080 --output DVI-I-1 --mode 1920x1200
        '';
        exwm.monitors = [
          ''0 "DP-4"''
          ''1 "DVI-I-1"''
        ];
        wantBattery = false;
      };
      programs.qutebrowser.settings.qt.force_software_rendering = "chromium";
    };

    systemConfigs.monitors = inputs.system-manager.lib.makeSystemConfig {
      modules = [
        inputs.self.systemManagerModules.main
        { home-manager.users.holschcc.imports = self.mkHomeModules [ "monitors-host" ]; }
      ];
      overlays = self.systemOverlays;
    };
  };
}
