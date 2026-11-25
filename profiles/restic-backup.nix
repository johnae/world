{
  adminUser,
  config,
  lib,
  ...
}: {
  age.secrets = {
    restic-env = {
      rekeyFile = ../secrets/restic.age;
      owner = "${toString adminUser.uid}";
    };
    restic-pw = {
      rekeyFile = ../secrets/restic-pw.age;
      owner = "${toString adminUser.uid}";
    };
  };

  ## The cache grows to several GB and would fill a tmpfs root.
  environment.persistence."/keep".directories = lib.mkIf config.ephemeralRoot [
    "/var/cache/restic-backups-remote"
  ];

  services.restic = {
    backups = {
      remote = {
        paths = [
          "/home/${adminUser.name}/Development"
          "/home/${adminUser.name}/Documents"
          "/home/${adminUser.name}/Sync"
          "/home/${adminUser.name}/Photos"
          "/home/${adminUser.name}/Mail"
        ];
        environmentFile = config.age.secrets.restic-env.path;
        passwordFile = config.age.secrets.restic-pw.path;
        repository = "s3:https://hel1.your-objectstorage.com/9000";
        initialize = true;
        timerConfig.OnCalendar = "*-*-* *:00:00";
        timerConfig.RandomizedDelaySec = "5m";
        ## What builds and dev shells make again on their own. Cargo's target directories alone
        ## were most of what got read every hour, and new builds most of what got uploaded.
        exclude = [
          "target"
          ".devenv"
          ".direnv"
          ".giant"
          ".terraform"
          "node_modules"
          "__pycache__"
          ".pytest_cache"
          ".zig-cache"
          "zig-out"
          ## wrath's store and builds, its local binary cache, and disk images.
          "/home/${adminUser.name}/Development/usrview/work"
          "/home/${adminUser.name}/Development/wrath-cache"
          "/home/${adminUser.name}/Development/*.img"
          "/home/${adminUser.name}/Development/.kern-tmp"
        ];
        ## Any directory marked as a cache with a CACHEDIR.TAG.
        extraBackupArgs = ["--exclude-caches"];
      };
    };
  };
}
