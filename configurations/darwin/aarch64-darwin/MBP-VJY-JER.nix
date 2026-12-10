{
  adminUser,
  hostName,
  inputs,
  pkgs,
  ...
}: {
  publicKey = "ssh-ed25519 AAAAC3NzaC1lZDI1NTE5AAAAII3whB+2bqDAIVKN/IMUmNQ9+xetwQzFwDwVxU38B6gE";
  age.rekey = {
    hostPubkey = "ssh-ed25519 AAAAC3NzaC1lZDI1NTE5AAAAII3whB+2bqDAIVKN/IMUmNQ9+xetwQzFwDwVxU38B6gE";
    storageMode = "local";
    localStorageDir = ../../../secrets/rekeyed + "/${hostName}";
  };

  # age.secrets = {
  #   openai-api-key = {
  #     file = ../../secrets/openai-api-key.age;
  #     owner = "${toString adminUser.uid}";
  #   };
  #   anthropic-api-key = {
  #     file = ../../secrets/anthropic-api-key.age;
  #     owner = "${toString adminUser.uid}";
  #   };
  # };

  imports = [
    ../../../profiles/home-manager.nix
    inputs.starmole.darwinModules.default
  ];

  #services.karabiner-elements.enable = true; ## doesn't work atm
  system.primaryUser = adminUser.name;
  system.defaults.dock.autohide = true;
  security.pam.services.sudo_local.touchIdAuth = true;
  system.defaults.trackpad.Clicking = true;
  system.defaults.NSGlobalDomain.AppleInterfaceStyle = "Dark";
  system.defaults.NSGlobalDomain."com.apple.trackpad.scaling" = 3.0;
  system.defaults.NSGlobalDomain."com.apple.trackpad.trackpadCornerClickBehavior" = 1;
  system.defaults.NSGlobalDomain.InitialKeyRepeat = 15;
  system.defaults.NSGlobalDomain.KeyRepeat = 2;
  system.defaults.NSGlobalDomain.ApplePressAndHoldEnabled = false;

  services.tailscale.enable = true;

  ## As root, for the tun device and sessions as other users. Config by hand in /etc/starmole.
  services.starmole.enable = true;

  nix.enable = false;

  users = {
    users.${adminUser.name} = {
      inherit (adminUser) uid;
      home = "/Users/${adminUser.name}";
      shell = pkgs.nushell; ## doesn't do anything on darwin I believe
    };
  };

  environment.systemPackages = let
    wezterm-local = pkgs.writeShellApplication {
      name = "wezterm-local";
      runtimeInputs = [pkgs.wezterm pkgs.nushell];
      text = ''
        export PATH="/Users/john/.nix-profile/bin:/etc/profiles/per-user/john/bin:/run/current-system/sw/bin:/nix/var/nix/profiles/default/bin:/usr/local/bin:/usr/bin:/usr/sbin:/bin:/sbin:$PATH"
        set +u
        # shellcheck disable=SC1091
        source /etc/bashrc
        set -u
        export SHELL=nu
        wezterm start --always-new-process "$@"
      '';
    };
    wezterm-local-mux = pkgs.writeShellApplication {
      name = "wezterm-local-mux";
      runtimeInputs = [pkgs.wezterm pkgs.nushell];
      text = ''
        export PATH="/Users/john/.nix-profile/bin:/etc/profiles/per-user/john/bin:/run/current-system/sw/bin:/nix/var/nix/profiles/default/bin:/usr/local/bin:/usr/bin:/usr/sbin:/bin:/sbin:$PATH"
        set +u
        # shellcheck disable=SC1091
        source /etc/bashrc
        set -u
        export SHELL=nu
        wezterm start --always-new-process --domain local-dev --attach "$@"
      '';
    };
  in [
    pkgs.bottom
    pkgs.devenv
    pkgs.fd
    pkgs.git
    pkgs.hyperfine
    pkgs.jq
    pkgs.rbw-atomic-unlock
    pkgs.ripgrep
    pkgs.sd
    pkgs.serpl
    pkgs.stats
    pkgs.vim
    pkgs.zip
    wezterm-local
    wezterm-local-mux
  ];

  fonts.packages = with pkgs; [
    emacs-all-the-icons-fonts
    etBook
    font-awesome_5
    google-fonts
    powerline-fonts
    roboto
    nerd-fonts.jetbrains-mono
    nerd-fonts.droid-sans-mono
    nerd-fonts.iosevka
    nerd-fonts.iosevka-term
    nerd-fonts.roboto-mono
  ];

  home-manager.useUserPackages = true;
  home-manager.useGlobalPkgs = true;

  environment.etc."zshrc.local".text = ''
    export SHELL=nu
  '';

  environment.etc."bash.local".text = ''
    export SHELL=nu
  '';

  ## this sets the PATH for GUI apps
  ## needs a restart
  launchd.user.agents = {
    user-paths = {
      command = "/bin/launchctl config user path '/Users/john/.nix-profile/bin:/etc/profiles/per-user/john/bin:/run/current-system/sw/bin:/nix/var/nix/profiles/default/bin:/usr/local/bin:/usr/bin:/usr/sbin:/bin:/sbin'";
      serviceConfig.RunAtLoad = true;
    };
  };

  home-manager.users.${adminUser.name} = {
    home.stateVersion = "25.05";
    home.username = "${adminUser.name}";
    home.homeDirectory = "/Users/${adminUser.name}";
    imports = [../../../users/profiles/mac.nix];
    inherit (adminUser) userinfo;
    programs.git.settings.user.email = "jeriksson@evroc.com";
  };
}
