{ inputs, ... }:

{
  flake.homeModules.bash = {
    imports = with inputs.self.homeModules; [
      lsp
      editorTools
    ];
    programs.emacs.init.ide.languages.bash.enable = true;
  };
}
