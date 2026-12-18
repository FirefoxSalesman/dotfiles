{ self, ... }:
{
  flake.homeModules.spellcheck =
    { pkgs, ... }:
    {
      imports = self.mkKeyedModules [ "vertico" ];
      home.packages = with pkgs; [
        hunspell
        hunspellDicts.en-us-large
      ];
      programs.emacs.init.usePackage.jinx = {
        enable = true;
        hook = [
          {
            names = [ "on-init-ui" ];
            actions = [ "'global-jinx-mode" ];
          }
        ];
        generalOneConfig.":n" = {
          "C-M-i" = "'jinx-correct";
          "]s" = "'jinx-next";
          "[s" = "'jinx-previous";
        };
      };
    };
}
