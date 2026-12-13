{
  lib,
  pkgs,
  ...
}: let
  inherit (pkgs.stdenv.hostPlatform) isDarwin;
  # Started from the Dock, a terminal on macOS gets launchd's bare environment:
  # take PATH from nix-darwin's /etc/bashrc, then run nushell.
  darwin-shell = pkgs.writeShellApplication {
    name = "ghostty-shell";
    text = ''
      export PATH="$HOME/.nix-profile/bin:/etc/profiles/per-user/$USER/bin:/run/current-system/sw/bin:/nix/var/nix/profiles/default/bin:/usr/local/bin:/usr/bin:/usr/sbin:/bin:/sbin:$PATH"
      set +u
      # shellcheck disable=SC1091
      source /etc/bashrc
      set -u
      export SHELL=nu
      exec ${pkgs.nushell}/bin/nu "$@"
    '';
  };
in {
  programs.ghostty = {
    enable = true;
    package =
      if isDarwin
      then pkgs.ghostty-bin
      else pkgs.ghostty;
    settings =
      {
        font-family = "JetBrainsMono Nerd Font";
        font-size = 14;
        theme = "nord-gogh";
        background-opacity = 0.91;
        cursor-style = "block";
        cursor-style-blink = false;
        # Shell integration would turn the cursor into a bar at the prompt.
        shell-integration-features = "no-cursor";
      }
      // lib.optionalAttrs (!isDarwin) {
        window-decoration = "none";
      }
      // lib.optionalAttrs isDarwin {
        background-blur = 20;
        # Hosts reached over ssh rarely know xterm-ghostty, and without its terminfo
        # backspace moves the cursor forward.
        term = "xterm-256color";
        command = "${darwin-shell}/bin/ghostty-shell";
      };
    # Nord as Gogh ships it, the scheme wezterm called "Nord (Gogh)".
    themes.nord-gogh = {
      background = "2e3440";
      foreground = "d8dee9";
      cursor-color = "eceff4";
      palette = [
        "0=#3b4252"
        "1=#bf616a"
        "2=#a3be8c"
        "3=#ebcb8b"
        "4=#81a1c1"
        "5=#b48ead"
        "6=#88c0d0"
        "7=#e5e9f0"
        "8=#4c566a"
        "9=#bf616a"
        "10=#a3be8c"
        "11=#ebcb8b"
        "12=#81a1c1"
        "13=#b48ead"
        "14=#8fbcbb"
        "15=#eceff4"
      ];
    };
  };
}
