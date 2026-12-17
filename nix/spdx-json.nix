# Copy of the derivation haskell.nix's lib/spdx/licenses.nix imports during evaluation.
# Remove this local derivation once https://github.com/ican-group/haskell.nix/issues/2734 is fixed.
pkgs: let
  spdxJson = pkgs.buildPackages.spdx-license-list-data.json or pkgs.buildPackages.spdx-license-list-data;
in
  pkgs.buildPackages.runCommand "spdx-json" {inherit (spdxJson) version;} ''
    mkdir $out
    cp ${spdxJson}/json/licenses.json $out
  ''
