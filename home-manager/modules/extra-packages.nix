{ self, ... }:
{
  flake.systemManagerModules.extraPackages =
    { pkgs, ... }:

    {
      environment.systemPackages = with pkgs; [
        wget
        zbar
        # scripts
        ezf
        hdmihelper
        pkg
      ];
    };
}
