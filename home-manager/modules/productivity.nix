{ self, ... }:

{
  flake.homeModules.jira = {
    imports = self.mkKeyedModules [ "org" ];
    programs.emacs.init.usePackage.org-jira = {
      enable = true;
      setopt = {
        jiralib-url = ''"https://tetramem.atlassian.net"'';
        org-jira-working-dir = ''"~/doc/jira"'';
      };
    };
  };
}
