{ self, ... }:

{
  flake.homeModules.docker = { pkgs, ... }: {
    imports = self.mkHomeModules [
      "editorTools"
      "lsp"
    ];
    programs.emacs.init.usePackage = {
      dockerfile-mode = {
        enable = true;
        mode = [ ''"Dockerfile.*\\'"'' ];
        extraPackages = [ pkgs.dockerfile-language-server ];
        eglot = true;
        hook = [
          {
            names = [ "dockerfile-ts-mode" ];
            actions = [ "'eglot-ensure" ];
          }
        ];
        symex = true;
      };

      docker = {
        enable = true;
        generalOne.global-leader."D" = "'docker";
      };
    };
  };

  flake.systemManagerModules.docker =
    { lib, nixosModulesPath, ... }:
    {
      imports = [
        (nixosModulesPath + "/virtualisation/podman")
        (nixosModulesPath + "/virtualisation/containers.nix")
      ];

      # System-manager does not ship these NixOS options, but the Podman
      # module reads them during evaluation.
      options = {
        virtualisation.docker.enable = lib.mkOption {
          type = lib.types.bool;
          default = false;
        };
        networking.proxy.envVars = lib.mkOption {
          type = lib.types.attrsOf lib.types.str;
          default = { };
        };
        networking.firewall.backend = lib.mkOption {
          type = lib.types.str;
          default = "iptables";
        };
        systemd.user.sockets = lib.mkOption {
          type = lib.types.attrs;
          default = { };
        };
        services.ghostunnel = lib.mkOption {
          type = lib.types.raw;
          default = { };
        };
      };

      config = {
        home-manager.users.holschcc.imports = self.mkHomeModules [ "docker" ];
        boot = lib.mkDefault { };
        virtualisation = {
          containers.storage.rootless.settings.storage.graphroot = "$HOME/.local/containers/storage";
          podman = {
            enable = true;
            dockerCompat = true;
            # System-manager does not manage host firewall rules.
            dns.openFirewall = false;
          };
        };
        # Ubuntu already ships this file.
        environment.etc."containers/policy.json".replaceExisting = true;
        users.groups.podman.members = [ "holschcc" ];
      };
    };
}
