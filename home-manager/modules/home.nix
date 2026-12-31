{
  self,
  inputs,
  lib,
  ...
}:
{
  imports = with inputs; [
    home-manager.flakeModules.home-manager
    flake-parts.flakeModules.easyOverlay
    wrapper-modules.flakeModules.wrappers
  ];
  systems = [ "x86_64-linux" ];
  flake = {
    mkKeyedModules =
      names:
      lib.map (name: {
        key = name;
        imports = [ inputs.self.homeModules."${name}" ];
      }) names;

    homeModules.main =
      { ... }:
      {
        imports =
          self.mkKeyedModules [
            "reader"
            "eshell"
            "bash"
            "canary"
            "chat"
            "dashboard"
            "dashTemplate"
            "gptelVc"
            "mcp"
            "nix"
            "elisp"
            "emacs"
            "emacsTheme"
            "exwm"
            # "ewm"
            "wm"
            "fileManager"
            "web"
            "qutebrowserTheme"
            "webAgent"
            "transparency"
            "posframes"
            "proced"
            "media"
            "notifications"
            "passwordManagement"
            # "sage"
            "shellConfig"
            "modeline"
            "denote"
            "spellcheck"
          ]
          ++ (with inputs; [
            emacs-init.homeModules.emacs-init
            emacs-init.homeModules.emacs-presets
          ]);

        # This value determines the Home Manager release that your configuration is
        # compatible with. This helps avoid breakage when a new Home Manager release
        # introduces backwards incompatible changes.
        #
        # You should not change this value, even if you update Home Manager. If you do
        # want to update the value, then make sure to first check the Home Manager
        # release notes.
        home.stateVersion = "23.05"; # Please read the comment before changing.
        # Let Home Manager install and manage itself.
        programs.home-manager.enable = true;

        nix.nixPath = [ "nixpkgs=${inputs.nixpkgs}" ];
        targets.genericLinux.gpu.enable = true;
      };
  };
}
