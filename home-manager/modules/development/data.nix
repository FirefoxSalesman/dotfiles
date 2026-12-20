{ self, ... }:

{
  flake.homeModules.dataLangs =
    { pkgs, ... }:

    {
      imports = self.mkKeyedModules [
        "lsp"
        "editorTools"
      ];
      programs.emacs.init = {
        ide.languages = {
          json.enable = true;
          toml.enable = true;
          yaml.enable = true;
          xml.enable = true;
        };

        usePackage.toml-ts-mode = {
          extraPackages = [ pkgs.tombi ];
          eglot = ''("tombi" "lsp")'';
        };
      };
    };
}
