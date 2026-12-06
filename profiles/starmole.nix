{
  config,
  inputs,
  lib,
  ...
}: {
  imports = [inputs.starmole.nixosModules.default];

  ## Root, so shells and commands run as the users each rule's `as` names. The config stays
  ## by hand in /etc/starmole: rules and services change often while trying things.
  services.starmole = {
    enable = true;
    runAsRoot = true;
  };

  environment.persistence."/keep".directories = lib.mkIf config.ephemeralRoot [
    {
      directory = "/etc/starmole";
      mode = "0700";
    }
  ];
  systemd.services.starmole.unitConfig = lib.mkIf config.ephemeralRoot {
    RequiresMountsFor = "/etc/starmole";
  };
}
