{
  self,
  inputs,
  lib,
  ...
}:
{
  imports = with inputs; [
    home-manager.flakeModules.home-manager
    flake-parts.flakeModules.easyOverlay
    wrapper-modules.flakeModules.wrappers
  ];
  systems = [ "x86_64-linux" ];
  flake = {
    mkHomeModules =
      names:
      lib.map (name: {
        key = name;
        imports = [ inputs.self.homeModules."${name}" ];
      }) names;
  };
}
