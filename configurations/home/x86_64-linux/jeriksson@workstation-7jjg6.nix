{
  inputs,
  system,
  username,
  ...
}: {
  imports = [
    ../../../users/profiles/headless.nix
    ../../../users/profiles/bizniz.nix
  ];
  age.rekey.hostPubkey = "ssh-ed25519 AAAAC3NzaC1lZDI1NTE5AAAAIKv+X8xssC74ykGACmXPWWsFZcz/Wrp/R1mPSE6ivQDa";
  home.homeDirectory = "/home/${username}";
  ## The root daemon runs this one: /etc/systemd/system/starmole.service starts
  ## ~/.nix-profile/bin/starmole, so a switch updates it and a restart picks it up.
  home.packages = [inputs.starmole.packages.${system}.default];
  userinfo = {
    email = "jeriksson@evroc.com";
    altEmail = "john@insane.se";
    fullName = "John Axel Eriksson";
    githubUser = "johnae";
    gitlabUser = "jeriksson";
    devRemote = "icarus";
  };
}
