{
  description = "Nixos config flake";

  inputs = {
    nixpkgs.url = "github:nixos/nixpkgs/nixos-unstable";
    nixpkgs-stable.url = "github:nixos/nixpkgs/nixos-26.05";
    emacs-overlay.url = "github:nix-community/emacs-overlay";
    flake-parts.url = "github:hercules-ci/flake-parts";
    import-tree.url = "github:vic/import-tree";
    agent-skills.url = "github:Kyure-A/agent-skills-nix";
    sops-nix = {
      url = "github:Mic92/sops-nix";
      inputs.nixpkgs.follows = "nixpkgs";
    };

    wrapper-modules.url = "github:BirdeeHub/nix-wrapper-modules";

    nur.url = "github:nix-community/NUR";
    stylix.url = "github:danth/stylix";

    apple-fonts.url = "github:Lyndeno/apple-fonts.nix";

    emacs-init.url = "github:firefoxsalesman/NixEmacs";

    emacs-mcp-server = {
      url = "github:rhblind/emacs-mcp-server";
      flake = false;
    };

    # ewm.url = "https://codeberg.org/ezemtsov/ewm/archive/master.tar.gz";

    home-manager = {
      url = "github:nix-community/home-manager";
      inputs.nixpkgs.follows = "nixpkgs";
    };

    system-manager = {
      url = "github:numtide/system-manager";
      inputs.nixpkgs.follows = "nixpkgs";
    };

    kmonad = {
      url = "github:kmonad/kmonad?dir=nix";
      inputs.nixpkgs.follows = "nixpkgs";
    };

    # Org-mode issue tracker backed by a SQLite engine.
    obr = {
      url = "github:jwiegley/obr";
      inputs.nixpkgs.follows = "nixpkgs";
    };

    serena = {
      url = "github:oraios/serena";
      inputs.nixpkgs.follows = "nixpkgs";
    };

    emacs-skills = {
      url = "github:xenodium/emacs-skills";
      flake = false;
    };

    grug-skill = {
      url = "github:maxPiroddi/grug";
      flake = false;
    };

    # emacs packages
    repeaters = {
      url = "github:mmarshall540/repeaters";
      flake = false;
    };

    ezf = {
      url = "github:firefoxsalesman/ezf";
      flake = false;
    };

    app-launcher = {
      url = "github:SebastienWae/app-launcher";
      flake = false;
    };

    doom-nano-modeline = {
      url = "github:ronisbr/doom-nano-modeline";
      flake = false;
    };

    mpc-wrapper = {
      url = "github:FirefoxSalesman/mpc-wrapper";
      flake = false;
    };

    exwm-qutebrowser = {
      url = "github:firefoxsalesman/qutebrowser.el";
      flake = false;
    };

    pertab = {
      url = "github:firefoxsalesman/pertab";
      flake = false;
    };

    roll = {
      url = "github:finalclass/emacs-roll";
      flake = false;
    };

    gptel-preset-collection = {
      url = "github:karthink/gptel-preset-collection";
      flake = false;
    };

    code-review = {
      url = "github:doomelpa/code-review";
      flake = false;
    };

    oglot = {
      url = "github:gav451/oglot";
      flake = false;
    };

    whisper = {
      url = "github:sachac/whisper.el";
      flake = false;
    };

    bragi = {
      url = "github:jjba23/bragi.el";
      flake = false;
    };

    agent-shell-sidebar = {
      url = "github:cmacrae/agent-shell-sidebar";
      flake = false;
    };

    agent-ui = {
      url = "github:smyrgeorge/agent-ui";
      flake = false;
    };

    agent-workspace = {
      url = "github:smyrgeorge/agent-workspace";
      flake = false;
    };

    slock = {
      url = "github:FirefoxSalesman/slock";
      flake = false;
    };

        # jj with git.ignore-LFS) from https://github.com/jj-vcs/jj/pull/9635
    jujutsu-lfs.url = "github:jj-vcs/jj/d89dd9c4ddcc1452e8683301a8f5301697e8cf7c";
  };

  outputs = inputs: inputs.flake-parts.lib.mkFlake { inherit inputs; } (inputs.import-tree ./modules);
}
