{ inputs, ... }:
{
  perSystem =
    { system, ... }:
    {
      overlayAttrs = {
        obr = inputs.obr.packages.${system}.default;
      };
    };
}
