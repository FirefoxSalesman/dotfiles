{ inputs, ... }:
{
  perSystem =
    {
      lib,
      pkgs,
      config,
      self',
      ...
    }:
    let
      nh = inputs.wrapper-modules.wrappers.nh.wrap {
        inherit pkgs;
        package = pkgs.nh;
        flake = "~/.config/home-manager";
      };
      sudoShim = pkgs.writeShellScriptBin "sudo" ''
        exec /usr/bin/doas "$@"
      '';
    in
    {
      overlayAttrs = { inherit (config.packages) pkg; };
      packages.pkg = pkgs.writeShellScriptBin "pkg" ''
        optimize() {
            ${lib.getExe nh} clean user -q
            nix-store --optimise
            doas pacman -Sc --noconfirm
        }
        
        rebuild() {
            ${lib.getExe nh} home switch -c $(printf "holschcc@" | cat - /etc/hostname)
        }
        
        system() {
            PATH=${sudoShim}/bin:$PATH nix run ~/.config/home-manager#system-manager -- switch --flake ~/.config/home-manager#$(cat /etc/hostname) --sudo
        }
        
        update() {
            nix flake update --flake ~/.config/home-manager/
            rebuild
            yay -Syu
        }
        
        help() {
            ${pkgs.coreutils}/bin/echo "help: display this message"
            ${pkgs.coreutils}/bin/echo "install [packages]: install packages with yay"
            ${pkgs.coreutils}/bin/echo "optimize: clean up package cache"
            ${pkgs.coreutils}/bin/echo "update: update all packages"
            ${pkgs.coreutils}/bin/echo "add: install a package"
            ${pkgs.coreutils}/bin/echo "rm: uninstall a package"
            ${pkgs.coreutils}/bin/echo "flake: perform a nix flake operation"
            ${pkgs.coreutils}/bin/echo "template: set up a devshell template"
            ${pkgs.coreutils}/bin/echo "tmp: temporarily install a package"
            ${pkgs.coreutils}/bin/echo "eval: pretty nix eval"
            ${pkgs.coreutils}/bin/echo "diff: get the difference between 2 nix derivations"
            ${pkgs.coreutils}/bin/echo "system: switch system-manager config"
        }
        
        eval() {
            nix eval $@ --log-format internal-json |& ${lib.getExe pkgs.nix-output-monitor} --json
        }
        
        diff() {
            ${lib.getExe pkgs.nix-diff} $@
        }
        
        getTemplates() {
            ${pkgs.coreutils}/bin/printf "bun\nc-cpp\nclojure\ncsharp\ncue\ndhall\nelixir\nelm\nempty\ngleam\ngo\nhashi\nhaskell\nhaxe\njava\njupyter\nkotlin\nlatex\nnickel\nnim\nnix\nnode\nocaml\nopa\nphp\nplatformio\nprotobuf\npulumi\npurescript\npython\nr\nruby\nrust\nrust-toolchain\nscala\nshell\nswi-prolog\nswift\nvlang\nzig" | ${self'.packages.ezf}/bin/ezf
        }
        
        template() {
          nix flake init --template "https://flakehub.com/f/the-nix-way/dev-templates/*#$(getTemplates)"
          ${pkgs.direnv}/bin/direnv allow
        }
        
        list() {
          yay -Qq
        }
        
        case "$1" in
          diff ) diff ''${@:2} ;;
          eval ) eval ''${@:2} ;;
          optimize ) optimize ;;
          update ) update ;;
          add ) yay -S ''${@:2} ;;
          rm ) yay -Rs ''${@:2} ;;
          flake ) nix flake ''${@:2} ;;
          tmp ) nix-shell -p ''${@:2};;
          rebuild ) rebuild ;;
          system ) system ;;
          template ) template ;;
          query ) list | ${pkgs.ripgrep}/bin/rg ''${@:2} ;;
          search ) ${lib.getExe nh} search ''${@:2} ;;
          help ) help ;;
        esac
      '';
    };
}
