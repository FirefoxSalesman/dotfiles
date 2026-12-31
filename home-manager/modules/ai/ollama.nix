{ self, ... }:

{
  flake = {
    homeModules.ollama.home.sessionVariables.OLLAMA_API_BASE = "http://127.0.0.1:11434";

    systemManagerModules.ollama =
      { nixosModulesPath, pkgs, ... }:
      {
        imports = [
          (nixosModulesPath + "/services/misc/ollama.nix")
        ];
        home-manager.users.holschcc.imports = self.mkHomeModules [ "ollama" ];
        environment.systemPackages = [ pkgs.ollama ];
        services.ollama.enable = true;
      };
  };
}
