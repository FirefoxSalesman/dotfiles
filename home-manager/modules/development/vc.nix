{ self, inputs, ... }:
{
  perSystem =
    {
      pkgs,
      lib,
      system,
      config,
      ...
    }:
    let
      epkgs = pkgs.emacs.pkgs;
    in
    {
      overlayAttrs = {
        inherit (inputs.jujutsu-lfs.packages.${system}) jujutsu;
        gitWrapped = config.packages.git;
      };
      emacsOverlayAttrs.code-review = config.packages.code-review;
      packages.code-review = epkgs.callPackage epkgs.trivialBuild rec {
        pname = "code-review";
        version = "pinned";
        src = inputs.code-review;
        propagatedUserEnvPkgs = with epkgs; [
          closql
          magit
          transient
          a
          ghub
          uuidgen
          deferred
          markdown-mode
          forge
          emojify
        ];
        buildInputs = propagatedUserEnvPkgs;
      };
    };

  flake = {
    wrappers.git =
      {
        lib,
        wlib,
        pkgs,
        ...
      }:
      {
        imports = [ wlib.wrapperModules.git ];
        settings = {
          github.user = "firefoxsalesman";
          gpg = {
            format = "openpgp";
            openpgp.program = lib.getExe pkgs.gnupg;
          };
        };
      };

    homeModules.vc =
      { pkgs, lib, ... }:
      {
        imports = self.mkKeyedModules [
          "ghostel"
          "ediff"
        ];
        home.packages = [ pkgs.gitWrapped ];
        programs.emacs.init = {
          ide = {
            magit = {
              enable = true;
              forge = true;
              todo = true;
            };
            git-modes.enable = true;
          };
          usePackage = {
            magit =
              let
                mkMajutsuCmd = name: magitCommand: majutsuCommand: ''
                  (defun efs/vcs-${name} ()
                                 "Do a magit/jutsu ${name} depending on what kind of repo we have."
                                  (interactive)
                                  (require 'majutsu)
                                  (if (majutsu-toplevel)
                                      (progn ${majutsuCommand})
                                      ${magitCommand}))
                '';
              in
              {
                setopt.magit-process-find-password-functions = [ "'magit-process-password-auth-source" ];
                preface = ''
                  (defun efs/vcs-status (&optional dir)
                                 "Do a magit/jutsu status depending on what kind of repo we have."
                                  (interactive)
                                  (require 'majutsu)
                                  (if (majutsu-toplevel dir)
                                      (progn (majutsu dir))
                                      (magit dir)))
                          ${mkMajutsuCmd "commit" "(magit-commit)" "(majutsu-bookmark-advance) (majutsu-commit)"}
                          ${mkMajutsuCmd "pull" "(magit-pull)" "(call-interactively 'majutsu-git-fetch)"}
                          ${mkMajutsuCmd "push" "(magit-push)" "(call-interactively 'majutsu-git-push)"}
                          ${mkMajutsuCmd "branch" "(call-interactively (magit-branch))" "(majutsu-bookmark)"}
                '';
                generalOne.project-prefix-map = {
                  "v" = "'efs/vcs-status";
                  "c" = "'efs/vcs-commit";
                  "p" = "'efs/vcs-pull";
                  "P" = "'efs/vcs-push";
                  "b" = "'efs/vcs-branch";
                };
                bindLocal.project-prefix-map = lib.mkForce { };
                generalOneConfig = {
                  magit-mode-map = {
                    "e" = "'evil-next-visual-line";
                    "B" = "'evil-goto-line";
                  };
                  magit-status-mode-map."j" = "'magit-unstage-files";
                };
              };

            code-review.enable = lib.mkForce false;

            majutsu = {
              enable = true;
              extraPackages = [ pkgs.jujutsu ];
              command = [ "majutsu-git-fetch" ];
              extraConfig = ":autoload majutsu-repository-config-id";
              hook = [
                {
                  names = [
                    "find-file"
                    "after-revert"
                  ];
                  actions = [ "'majutsu-conflict-ensure-mode" ];
                }
              ];
              generalTwoConfig.":n".majutsu-mode-map = {
                "e" = "'evil-next-visual-line";
                "o" = "'evil-previous-visual-line";
                "B" = "'evil-goto-line";
                "RET" = "'majutsu-edit";
              };
              setopt.majutsu-display-buffer-function = "'majutsu-display-buffer-same-window-except-diff-v1";
              config = ''
                (magit-add-section-hook
                 'majutsu-log-sections-hook #'magit-todos--insert-todos nil 'append)
                (majutsu-forge-mode)
              '';
            };

            forge.config = ''
              (add-to-list 'forge-alist '("gitlab.tetramem-eng.com" "gitlab.tetramem-eng.com/api/v4" "gitlab.tetramem-eng.com"
                forge-gitlab-repository))'';
          };
        };
      };
  };
}
