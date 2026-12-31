{ self, ... }:
{
  flake.systemManagerModules.extraPackages =
    { pkgs, ... }:

    {
      environment.systemPackages = with pkgs; [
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
