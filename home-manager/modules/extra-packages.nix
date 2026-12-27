{ self, ... }:
{
  flake.homeModules.extraPackages =
    { pkgs, ... }:

    {
      home.packages = with pkgs; [
        blockbench
        wget
        zbar
        obr
        # scripts
        ezf
        hdmihelper
        pkg
      ];
    };
}
