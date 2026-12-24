# What CI builds and caches for one system, as "ATTR OUTPATH DRV^OUTPUT" lines, the
# last for nix build to take without evaluating anything again: the hosts' systems
# and the CI package matrix, less the disk images, which are too big for the cache.
system: flake: let
  inherit (builtins) attrNames concatStringsSep filter match;
  image = name: match ".*-(qcow2|containerdisk|diskformat)" name != null;
  matrix =
    {
      x86_64-linux = flake.github-actions-package-matrix-x86-64-linux;
      aarch64-darwin = flake.github-actions-package-matrix-aarch64-darwin;
    }
    .${system}
    .pkg;
  packages =
    map (n: {
      attr = "packages.${system}.${n}";
      drv = flake.packages.${system}.${n};
    })
    (filter (n: !image n) matrix);
  darwin = map (n: {
    attr = "darwinConfigurations.${n}.system";
    drv = flake.darwinConfigurations.${n}.system;
  }) (attrNames flake.darwinConfigurations);
  nixos = map (n: {
    attr = "nixosConfigurations.${n}.config.system.build.toplevel";
    drv = flake.nixosConfigurations.${n}.config.system.build.toplevel;
  }) (filter (n: flake.nixosConfigurations.${n}.pkgs.stdenv.hostPlatform.system == system)
    (attrNames flake.nixosConfigurations));
  hosts =
    if system == "aarch64-darwin"
    then darwin
    else nixos;
in
  concatStringsSep "" (map (x: "${x.attr} ${x.drv.outPath} ${x.drv.drvPath}^${x.drv.outputName}\n") (hosts ++ packages))
