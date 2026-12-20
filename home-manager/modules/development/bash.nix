{ self, ... }:

{
  flake.homeModules.bash = {
    imports = self.mkKeyedModules [
      "lsp"
      "editorTools"
    ];
    programs.emacs.init.ide.languages.bash.enable = true;
  };
}
