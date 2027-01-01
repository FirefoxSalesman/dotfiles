{ self, ... }:
let
  host = self.factory.host {
    name = "monitors";
    features = [ "personalMachine" ];
    home = {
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
  };
in
{
  flake.homeModules.monitors-host = host.homeModules.monitors-host;
  flake.systemConfigs.monitors = host.systemConfigs.monitors;
}
