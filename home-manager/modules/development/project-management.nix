{ inputs, ... }:
{
  perSystem =
    { pkgs, ... }:
    let
      epkgs = pkgs.emacs.pkgs;
    in
    {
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

  flake.homeModules.development =
    { pkgs, lib, ... }:
    {
      programs = {
        mcp.servers.jj = {
          command = "${pkgs.nodejs}/bin/npx";
          args = [
            "-y"
            "jj-mcp-server"
          ];
        };
        emacs.init = {
          ide = {
            magit = {
              enable = true;
              forge = true;
              todo = true;
            };
            project = true;
          };
          usePackage = {
            git-modes = {
              enable = true;
              mode = [
                ''("/\\.gitattributes\\'" . gitattributes-mode)''
                ''("/info/attributes\\'" . gitattributes-mode)''
                ''("/git/attributes\\'" . gitattributes-mode)''
                ''("/\\.gitconfig\\'" . gitconfig-mode)''
                ''("/\\.git/config\\'" . gitconfig-mode)''
                ''("/modules/.*/config\\'" . gitconfig-mode)''
                ''("/git/config\\'" . gitconfig-mode)''
                ''("/\\.gitmodules\\'" . gitconfig-mode)''
                ''("/etc/gitconfig\\'" . gitconfig-mode)''
                ''("/\\.gitignore\\'" . gitignore-mode)''
                ''("/info/exclude\\'" . gitignore-mode)''
                ''("/git/ignore\\'" . gitignore-mode)''
              ];
            };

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
              };
              setopt.majutsu-display-buffer-function = "'majutsu-display-buffer-same-window-except-diff-v1";
              config = ''
                (magit-add-section-hook 'majutsu-log-sections-hook #'magit-todos--insert-todos nil 'append)
                        (majutsu-forge-mode)
              '';
            };

            project.setopt.project-compilation-buffer-name-function = "'project-prefixed-buffer-name";

            projection-ibuffer = {
              enable = true;
              generalOne.project-prefix-map = {
                C-b = ''`("ibuffer" . ,(cmd! (ibuffer) (ibuffer-filter-by-projection-root (project-current))))'';
                i = '''("info" . projection-show-project-info)'';
              };
            };

            consult-compile-multi = {
              enable = true;
              after = [ "compile-multi" ];
              config = "(consult-compile-multi-mode)";
            };

            compile-multi-nerd-icons = {
              enable = true;
              after = [ "compile-multi" ];
            };

            projection-multi = {
              custom.projection-gradle-use-daemon = false;
              config = ''
                (advice-add
                 'projection-multi-npm-scripts--targets-from-file2
                 :override
                 (lambda ()
                   (hash-table-keys
                    (gethash
                     "scripts"
                     (with-temp-buffer
                       (insert-file-contents
                        (expand-file-name
                         (concat (project-root (project-current)) "package.json")))
                       (json-parse-string (buffer-string)))))))
                
                (with-eval-after-load 'projection-types
                  (advice-add
                   'projection-gradle-run-build
                   :override (lambda () (projection-gradle--command "build")))
                
                  (oset
                   projection-project-type-gradle
                   run
                   "./gradlew --no-daemon --parallel runClient"))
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
