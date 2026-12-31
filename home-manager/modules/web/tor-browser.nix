{ self, ... }:
{
  flake.homeModules.torBrowser = { pkgs, ... }: {
    imports = self.mkHomeModules [ "bufler" ];
    hosts.buflerGroups.Browsers = [ ''(name-match "Tor Browser" (rx bos "Tor Browser"))'' ];
    home.packages = [ pkgs.tor-browser ];
  };
}
