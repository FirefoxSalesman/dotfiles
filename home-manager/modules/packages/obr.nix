{ inputs, ... }:
{
  perSystem =
    { system, ... }:
    {
      overlayAttrs = { inherit (inputs.obr.packages.${system}) obr; };
    };
}
