{ inputs, self, ... }:
{
  flake = {
    homeModules.main = {
      # This value determines the Home Manager release that your configuration is
      # compatible with. This helps avoid breakage when a new Home Manager release
      # introduces backwards incompatible changes.
      #
      # You should not change this value, even if you update Home Manager. If you do
      # want to update the value, then make sure to first check the Home Manager

      home.stateVersion = "23.05"; # Please read the comment before changing.
      # Let Home Manager install and manage itself.
      programs.home-manager.enable = true;

      nix.nixPath = [ "nixpkgs=${inputs.nixpkgs}" ];
      targets.genericLinux.gpu.enable = true;
    };

    systemManagerModules.home = {
      imports = [ inputs.home-manager.nixosModules.home-manager ];
      home-manager.users.holschcc.imports = self.mkHomeModules [ "main" ];
      home-manager = {
        useGlobalPkgs = true;
        useUserPackages = false;
        enableLegacyProfileManagement = true;
      };

      # Shadow entry for the host account. Home Manager reads name, home, and

      users.users.holschcc = {
        enable = false;
        isNormalUser = true;
        uid = 1000;
        home = "/home/holschcc";
        group = "users";
      };

      # Activation needs the host's nix-env (and systemctl) from /usr/bin.
      systemd.services.home-manager-holschcc.path = [ "/usr" ];
    };
  };
}
