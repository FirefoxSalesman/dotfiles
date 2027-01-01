{
  self,
  inputs,
  lib,
  ...
}:
{
  flake.factory.host =
    {
      name,
      features ? [ ],
      home ? null,
      systemModules ? [ ],
    }:
    let
      hostModule = "${name}-host";
    in
    {
      homeModules."${hostModule}".imports =
        self.mkHomeModules features ++ lib.optional (home != null) home;

      systemConfigs.${name} = inputs.system-manager.lib.makeSystemConfig {
        modules = [
          self.systemManagerModules.main
          {
            home-manager.users.holschcc.imports = self.mkHomeModules [ hostModule ];
          }
        ]
        ++ systemModules;
        overlays = [
          inputs.emacs-overlay.overlay
          inputs.emacs-init.overlay
          inputs.nur.overlays.default
          inputs.self.overlays.default
          # inputs.ewm.overlays.default
        ];
      };
    };
}
