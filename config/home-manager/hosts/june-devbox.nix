{ config, ... }:
let
  home = config.home.homeDirectory;

  # S3 credentials come from the instance role (IMDS); the bucket keeps
  # noncurrent versions for 30 days and the role cannot purge them.
  repository = "s3:s3.us-west-2.amazonaws.com/june-devbox-restic/home";
  passwordFile = config.sops.secrets.restic-password.path;
in
{
  sops.secrets.restic-password.path = "${config.xdg.configHome}/restic/password";

  services.restic = {
    enable = true;
    backups = {
      home = {
        inherit repository passwordFile;
        initialize = true;
        paths = [ home ];
        exclude = [
          "${home}/.cache"
          "${home}/.config/sops-nix"
          "${home}/.local/share/containers"
          "${home}/.local/share/Trash"
          "${home}/.npm"
          "${home}/.proto"
          "${home}/.vscode-server"
          "${home}/go/pkg"
          ".direnv"
          "node_modules"
        ];
        extraBackupArgs = [
          "--exclude-caches"
          "--one-file-system"
        ];
        timerConfig = {
          OnCalendar = "hourly";
          RandomizedDelaySec = "10m";
          Persistent = true;
        };
      };

      prune = {
        inherit repository passwordFile;
        pruneOpts = [
          "--keep-hourly 24"
          "--keep-daily 14"
          "--keep-weekly 8"
          "--keep-monthly 6"
        ];
        timerConfig = {
          OnCalendar = "*-*-* 11:30:00 UTC";
          Persistent = true;
        };
      };
    };
  };

  systemd.user.services = {
    restic-backups-home.Unit.After = [ "sops-nix.service" ];
    restic-backups-prune.Unit.After = [ "sops-nix.service" ];
  };
}
