{ self, ... }:
{
  flake.homeModules = {
    chat = { pkgs, ... }: {
      imports = self.mkKeyedModules [ "bufler" ];
      hosts.buflerGroups.Chat = [ ''(name-match "Thunderbird" (rx bos "Thunderbird"))'' ];
      home.packages = [ pkgs.thunderbird ];
    };
    personalChat = {
      imports = self.mkKeyedModules [ "bufler" ];
      hosts.buflerGroups.Chat = [ ''(name-match "vesktop" (rx bos "vesktop"))'' ];
      programs.vesktop = {
        enable = true;
        settings = {
          minimizeToTray = false;
          tray = false;
          hardwareAcceleration = true;
        };
        vencord.settings = {
          autoUpdate = false;
          autoUpdateNotification = false;
          plugins = {
            FakeNitro.enabled = true;
            AnonymizeFileNames.enabled = true;
            BetterSettings.enabled = true;
            FixYoutubeEmbeds.enabled = true;
            ImageZoom.enabled = true;
            YoutubeAdblock.enabled = true;
          };
        };
      };
    };
  };
}
