{ self, ... }:

{
  flake.homeModules.ledger = {
    imports = self.mkKeyedModules [
      "vertico"
      "corfu"
      "bufler"
    ];
    hosts.buflerGroups.Ledger = [
      ''(mode-match "ledger-mode" (rx bos "ledger-"))''
      ''(mode-match "ledger-report-mode" (rx bos "ledger-"))''
    ];
    programs.emacs.init = {
      completions.tempel.templates.ledger-mode = {
        payroll = ''p "Rose-Hulman Payroll" n> "Income:TeachingAssistant" > "-" p n> "*Assets:Checking"'';
        checking = ''"Assets:Checking"'';
      };
      ide.languages.ledger.enable = true;
    };
  };
}
