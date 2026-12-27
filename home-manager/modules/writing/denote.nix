{ self, ... }:
{
  flake.homeModules.denote =
    { config, pkgs, ... }:

    {
      imports = self.mkKeyedModules [
        "org"
        "vertico"
      ];

      hosts.buflerGroups.Notes = [ ''(dir "~/doc/denote/")'' ];
      programs.emacs.init = {
        writing.denote = {
          enable = true;
          sequence = true;
        };
        usePackage = {
          denote = {
            preface = ''
              (defun efs/get-denote-file ()
              	      (denote-file-prompt nil "Select file"))
            '';
            generalOne.global-leader.oc = "'denote-create-note";
            setopt.denote-known-keywords = [
              ''"quotes"''
              ''"chem"''
              ''"emacs"''
              ''"java"''
              ''"physics"''
              ''"calculus"''
              ''"minecraft"''
              ''"de"''
              ''"proofs"''
              ''"csse230"''
              ''"os"''
              ''"databases"''
              ''"scifi"''
              ''"softwarerequirements"''
              ''"anthropology"''
              ''"theoryofcomputation"''
              ''"parallelcomp"''
              ''"cybersecurity"''
              ''"probstats"''
              ''"scheme"''
              ''"dreams"''
              ''"softwaredevelopment"''
              ''"ethics"''
              ''"plp"''
              ''"malwareanalysis"''
              ''"bio"''
              ''"ai"''
              ''"python"''
              ''"resolve"''
              ''"psychology"''
              ''"algorithmanalysis"''
              ''"music"''
              ''"people"''
              ''"interview"''
              ''"rust"''
              ''"tetramem"''
            ];
          };

          org-semantic = {
            enable = true;
            setopt.org-semantic-vault-root = ''"~/doc/denote"'';
            generalOne.global-leader = {
              oS = '''(:ignore t :which-key "semantic")'';
              oSf = "'org-semantic-find";
              oSp = "'org-semantic-find-at-point";
              oSr = "'org-semantic-reindex";
            };
            config = "(org-semantic-auto-reindex-mode)";
          };
        };
      };
    };
}
