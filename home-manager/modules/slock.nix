{ inputs, ... }:

{
  perSystem =
    {
      pkgs,
      config,
      ...
    }:
    {
      overlayAttrs = { inherit (config.packages) slock; };

      packages.slock = pkgs.stdenv.mkDerivation {
        pname = "slock";
        version = "1.4";
        src = inputs.slock;

        buildInputs = [
          pkgs.xorgproto
          pkgs.libx11
          pkgs.libxext
          pkgs.libxrandr
          pkgs.libxcrypt
        ];

        postPatch = ''
          rm -f slock slock.o explicit_bzero.o
          sed -i '/chmod u+s/d' Makefile
          sed -i \
            -e 's|^INCS = .*|INCS = -I.|' \
            -e 's|^LIBS = .*|LIBS = -lc -lcrypt -lX11 -lXext -lXrandr|' \
            config.mk
        '';

        makeFlags = [
          "CC:=$(CC)"
        ];

        installFlags = [
          "PREFIX=${placeholder "out"}"
          "MANPREFIX=${placeholder "out"}/share/man"
        ];

        meta = {
          description = "Simple X display locker (Holscher's build)";
          homepage = "https://github.com/FirefoxSalesman/slock";
          license = pkgs.lib.licenses.mit;
          mainProgram = "slock";
          platforms = pkgs.lib.platforms.linux;
        };
      };
    };

  flake.systemManagerModules.slock = { nixosModulesPath, ... }: {
    imports = [ (nixosModulesPath + "/programs/slock.nix") ];
    programs.slock.enable = true;
  };
}
