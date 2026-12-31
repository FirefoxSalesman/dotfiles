{ self, ... }:

{
  flake.homeModules.bash =
    { pkgs, lib, ... }:
    {
      imports = self.mkHomeModules [ "shellAliases" ];
      programs = {
        direnv.enableBashIntegration = true;

        starship = {
          enable = true;
          enableBashIntegration = true;
        };

        bash = {
          initExtra = "${lib.getExe pkgs.pfetch}";
          shellAliases.z = "cd ./$(ls -d */ .*/ | ${lib.getExe pkgs.ezf})";
        };
      };
    };
}
