# Hyperspool runners as launchd daemons on macOS, one per org and each as its
# own user, so one org's steps can't reach another's runner.
#
# The daemons run as root only to keep the binary and the tokens out of the
# runners' reach: the published runner goes into a root-owned directory after
# its checksum matches the published SHA256SUMS, and each runner starts as its
# user with its token on stdin. Steps run as that user, so they can neither
# read the token nor replace the binary.
#
# A runner's secret is a registration token, traded at the first start for the
# runner's own token, which no person sees and which stays in a root-only
# directory. To register again, revoke the old token, delete it from there and
# give the runner a new registration.
#
# Every morning the newest published runner is fetched, and the runners are
# restarted if it changed. A restart hands a running step back, to be run
# again from the start.
{
  config,
  lib,
  pkgs,
  ...
}: let
  inherit (lib) mkOption mkIf types concatStringsSep mapAttrs' mapAttrsToList nameValuePair;
  cfg = config.services.hyperspool-runners;
  dir = "/var/lib/hyperspool-runner";
  bin = "${dir}/bin/hyperspool-runner";
  user = name: "runner-${name}";
  label = name: "hyperspool-runner-${name}";

  # Installs the published runner if it differs from the one installed. Exits
  # 0 when it installed one, 1 when it kept what is there.
  fetch = pkgs.writeShellScript "hyperspool-runner-fetch" ''
    set -u
    PATH=${lib.makeBinPath [pkgs.coreutils pkgs.curl pkgs.gawk]}
    file=hyperspool-runner-darwin-aarch64
    install -d -o root -g wheel -m 755 "${dir}" "${dir}/bin"
    tmp=$(mktemp -d "${dir}/fetch.XXXXXX")
    trap 'rm -rf "$tmp"' EXIT
    if ! curl -fsSL "${cfg.url}/download/SHA256SUMS" -o "$tmp/SHA256SUMS"; then
      echo "hyperspool-runner: couldn't fetch SHA256SUMS; keeping the installed runner" >&2
      exit 1
    fi
    want=$(awk -v f="$file" '$2 == f { print $1 }' "$tmp/SHA256SUMS")
    if [ -z "$want" ]; then
      echo "hyperspool-runner: no $file in SHA256SUMS; keeping the installed runner" >&2
      exit 1
    fi
    if [ -x "${bin}" ] && [ "$(sha256sum "${bin}" | cut -d' ' -f1)" = "$want" ]; then
      exit 1
    fi
    if curl -fsSL "${cfg.url}/download/$file" -o "$tmp/$file" \
      && [ "$(sha256sum "$tmp/$file" | cut -d' ' -f1)" = "$want" ]; then
      chmod 755 "$tmp/$file"
      mv -f "$tmp/$file" "${bin}"
      echo "hyperspool-runner: installed $want" >&2
      exit 0
    fi
    echo "hyperspool-runner: download or checksum failed; keeping the installed runner" >&2
    exit 1
  '';

  runner = name: r: let
    home = "${dir}/${name}";
    token = "${dir}/tokens/${name}";
  in
    nameValuePair (label name) {
      path = cfg.runtimePackages ++ ["/usr/bin" "/bin" "/usr/sbin" "/sbin"];
      script = ''
        set -u
        umask 077
        ${fetch} || true
        [ -x "${bin}" ] || { echo "hyperspool-runner: no runner yet" >&2; exit 1; }
        install -d -o root -g wheel -m 700 "${dir}/tokens"
        if [ ! -s "${token}" ]; then
          if HYPERSPOOL_TOKEN_FILE="${r.registrationFile}" "${bin}" register \
            --url "${cfg.url}" > "${token}.new"; then
            mv "${token}.new" "${token}"
            echo "hyperspool-runner: registered ${name}" >&2
          else
            rm -f "${token}.new"
            exit 1
          fi
        fi
        install -d -o ${user name} -g ${user name} -m 700 "${home}" "${home}/work"
        # The shell, as root, hands the token over on stdin, through a pipe: on
        # macOS, opening /dev/stdin opens a redirected file again, as the runner.
        exec /usr/bin/sudo -u ${user name} -H /usr/bin/env -i \
          PATH="$PATH" HOME="${home}" TMPDIR="${home}/work" \
          HYPERSPOOL_TOKEN_FILE=/dev/stdin \
          "${bin}" --url "${cfg.url}" --tags "${concatStringsSep "," r.tags}" \
          --workdir "${home}/work" < <(cat "${token}")
      '';
      serviceConfig = {
        RunAtLoad = true;
        KeepAlive = true;
        # A failed start (no network at boot) is tried again, not hammered.
        ThrottleInterval = 30;
        ProcessType = "Interactive";
        # launchd's default of 256 open files is far too few for nix fetching a
        # flake's inputs; steps inherit this. 10240 is macOS's OPEN_MAX.
        SoftResourceLimits.NumberOfFiles = 10240;
        HardResourceLimits.NumberOfFiles = 10240;
        StandardOutPath = "/var/log/${label name}.log";
        StandardErrorPath = "/var/log/${label name}.log";
      };
    };
in {
  options.services.hyperspool-runners = {
    url = mkOption {
      type = types.str;
      default = "https://hyperspool.dev";
    };

    runners = mkOption {
      description = "Runners by name; each runs as the user runner-<name>.";
      default = {};
      type = types.attrsOf (types.submodule {
        options = {
          uid = mkOption {
            type = types.int;
            description = "The runner user's uid and gid.";
          };
          registrationFile = mkOption {
            type = types.str;
            description = "A root-readable file holding the registration token, used once.";
          };
          tags = mkOption {
            type = types.listOf types.str;
            default = [];
            description = "Tags to offer, limited to the ones on the token.";
          };
        };
      });
    };

    runtimePackages = mkOption {
      type = types.listOf (types.either types.package types.str);
      default = [];
      description = "Packages, or directories as they are, on the runners' PATH and so on their steps', before the system's.";
    };
  };

  config = mkIf (cfg.runners != {}) {
    users.users = mapAttrs' (name: r:
      nameValuePair (user name) {
        inherit (r) uid;
        gid = r.uid;
        home = "${dir}/${name}";
        shell = "/usr/bin/false";
        description = "hyperspool runner ${name}";
        isHidden = true;
      })
    cfg.runners;
    users.groups = mapAttrs' (name: r:
      nameValuePair (user name) {
        gid = r.uid;
        members = [(user name)];
      })
    cfg.runners;
    users.knownUsers = mapAttrsToList (name: _: user name) cfg.runners;
    users.knownGroups = mapAttrsToList (name: _: user name) cfg.runners;

    launchd.daemons =
      mapAttrs' runner cfg.runners
      // {
        hyperspool-runner-update = {
          script = ''
            if ${fetch}; then
              ${concatStringsSep "\n" (mapAttrsToList (name: _: "/bin/launchctl kickstart -k system/org.nixos.${label name}")
                cfg.runners)}
            fi
          '';
          serviceConfig = {
            StartCalendarInterval = [
              {
                Hour = 5;
                Minute = 30;
              }
            ];
            StandardOutPath = "/var/log/hyperspool-runner-update.log";
            StandardErrorPath = "/var/log/hyperspool-runner-update.log";
          };
        };
      };
  };
}
