{config, ...}: let
  inherit (config.home) homeDirectory;
in {
  programs.ssh = {
    enable = true;
    enableDefaultConfig = false;
    # At the top, so a host's settings there win over the defaults below:
    # ssh takes the first value it finds.
    includes = ["${homeDirectory}/.ssh/config.d/*.conf"];
    settings = {
      "*" = {
        ControlPersist = "30m";
        ControlMaster = "auto";
        ControlPath = "~/.ssh/master-%r@%n:%p";
        # A connection that died (lid closed, another network) is noticed
        # in about 30s, so the master goes and the next ssh connects anew.
        ServerAliveInterval = 15;
        ServerAliveCountMax = 2;
        HashKnownHosts = false;
        ForwardAgent = true;
        AddKeysToAgent = "no";
        Compression = false;
      };
      "*.compute.amazonaws.com" = {
        ForwardAgent = false;
        StrictHostKeyChecking = "no";
        UserKnownHostsFile = "/dev/null";
      };
      "github github.com" = {
        HostName = "github.com";
        User = "git";
        ForwardAgent = false;
        PreferredAuthentications = "publickey";
        ControlMaster = "no";
        ControlPath = "none";
      };
    };
  };
}
