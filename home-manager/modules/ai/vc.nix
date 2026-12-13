{ inputs, ... }:
{
  flake.homeModules.gptelVc =
    { pkgs, lib, ... }:
    {
      imports = with inputs.self.homeModules; [
        gptel
        vc
      ];
      programs = {
        mcp.servers.jj = {
          enabled = true;
          command = "${pkgs.nodejs}/bin/npx";
          args = [
            "-y"
            "jj-mcp-server"
          ];
        };
        emacs.init.usePackage = {
          majutsu = {
            generalTwoConfig.":n".majutsu-jjdescription-mode-map."A" = "'gptel-majutsu-generate-message";
            config = ''
              
            '';
          };

          hutch = {
            enable = true;
            after = [ "magit" ];
            setopt.hutch-scopes = [ "':unpushed" ];
            config = ''
              (hutch-add-review-binding)
              
              ;; `hutch-backend' is nil by default and `hutch--review-scope' errors
              ;; instead of falling back to `gptel-backend' as its docstring claims.
              (advice-add
               'hutch-magit-review
               :around
               (lambda (original-fun &rest args)
                 (require 'gptel)
                 (let ((hutch-backend (or hutch-backend gptel-backend)))
                   (apply original-fun args))))
              
              (general-advice-add
               'hutch--collect-unpushed
               :around
               (lambda (original-fun &rest args)
                 (require 'majutsu)
                 (if-let ((root (majutsu-toplevel)))
                     (let* ((default-directory root)
                            ;; Snapshot first: the head commit must contain the
                            ;; current working-copy changes.
                            (head
                             (majutsu-jj-string
                              "log" "-r" "@" "--no-graph" "-T" "commit_id"))
                            ;; Closest remote bookmark that is an ancestor of @ is
                            ;; the pushed frontier; everything after it is unpushed.
                            (base
                             (majutsu-jj-string
                              "log"
                              "-r"
                              "heads(remote_bookmarks() & ::@)"
                              "--no-graph"
                              "-T"
                              "commit_id"))
                            (manifest
                             (and head base (hutch--git-diff-numstat base head))))
                       (and manifest
                            (hutch--make-scope :unpushed head base manifest)))
                   (apply original-fun args))))
            '';
          };
        };
      };
    };
}
