{ self, ... }:
{
  flake.homeModules = {
    singleMonitorMachine = {
      hosts = {
        xrandr-command = ''
          xrandr --setprovideroutputsource modesetting NVIDIA-0
          xrandr --auto
          xrandr --dpi 96
        '';
        exwm.monitors = [ ''0 "eDP-1-1"'' ];
        wantBattery = true;
      };
    };
    personalMachine.imports = self.mkHomeModules [
      "gaming"
      "ledger"
      "webdev"
      "torBrowser"
      "personalAgents"
      "gptelPersonal"
      "minecraft"
      "personalChat"
    ];
  };
}
