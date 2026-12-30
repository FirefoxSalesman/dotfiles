{
  flake.systemManagerModules.ollama =
    { nixosModulesPath, pkgs, ... }:
    {
      imports = [
        (nixosModulesPath + "/services/misc/ollama.nix")
      ];
      environment.systemPackages = [ pkgs.ollama ];

      services.ollama.enable = true;
    };
}
