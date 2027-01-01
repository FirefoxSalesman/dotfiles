{
  self,
  inputs,
  lib,
  flake-parts-lib,
  ...
}:
{
  options.flake = flake-parts-lib.mkSubmoduleOptions {
    factory = lib.mkOption {
      type = lib.types.attrsOf lib.types.unspecified;
      default = { };
      description = "Factory aspect functions.";
    };
  };

  imports = with inputs; [
    home-manager.flakeModules.home-manager
    flake-parts.flakeModules.easyOverlay
    wrapper-modules.flakeModules.wrappers
  ];

  config = {
    systems = [ "x86_64-linux" ];
    flake = {
      mkHomeModules =
        names:
        lib.map (name: {
          key = name;
          imports = [ inputs.self.homeModules."${name}" ];
        }) names;
    };
  };
}
