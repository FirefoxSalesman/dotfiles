{ self, ... }:

{
  flake.homeModules.bash = {
    imports = self.mkHomeModules [
      "lsp"
      "editorTools"
    ];
    programs.emacs.init.ide.languages.bash.enable = true;
  };
}
