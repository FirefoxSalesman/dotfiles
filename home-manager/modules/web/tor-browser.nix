{ self, ... }:
{
  flake.homeModules.torBrowser = { pkgs, ... }: {
    imports = self.mkKeyedModules [ "bufler" ];
    hosts.buflerGroups.Browsers = [ ''(name-match "Tor Browser" (rx bos "Tor Browser"))'' ];
    home.packages = [ pkgs.tor-browser ];
  };
}
