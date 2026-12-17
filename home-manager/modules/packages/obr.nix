{ inputs, ... }:
{
  perSystem =
    { system, ... }:
    {
      overlayAttrs = {
        obr = inputs.obr.packages.${system}.default.overrideAttrs (old: {
          # `obr serve` (MCP over stdio) is behind a non-default cargo feature.
          cargoBuildFeatures = (old.cargoBuildFeatures or [ ]) ++ [ "mcp" ];
          # Use split stdio transport so notifications can be sent while the
          # receive half is blocked (needed for modern `subscriptions/listen`).
          patches = (old.patches or [ ]) ++ [ ./obr-mcp-stdio-split.patch ];
        });
      };
    };
}
