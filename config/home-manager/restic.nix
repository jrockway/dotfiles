{
  config,
  lib,
  pkgs,
  ...
}:
let
  cfg = config.resticHome;
  home = config.home.homeDirectory;
  aws = lib.getExe config.programs.awscli.package;

  repository = "s3:s3.us-west-2.amazonaws.com/june-devbox-restic/${cfg.repositoryPath}";
  passwordFile = config.sops.secrets.restic-password.path;
  separatePrune = cfg.pruneSchedule != null;
  pruneOpts = [
    "--keep-hourly 24"
    "--keep-daily 14"
    "--keep-weekly 8"
    "--keep-monthly 6"
  ];
  units = [ "restic-backups-home" ] ++ lib.optional separatePrune "restic-backups-prune";

  stampDir = "${config.xdg.stateHome}/restic";
  stamp = "${stampDir}/home-last-success";

  # Writes the AWS credentials file that the unit's EnvironmentFile reads; exit 1 skips the run.
  condition = pkgs.writeShellApplication {
    name = "restic-home-condition";
    runtimeInputs = [ pkgs.coreutils ];
    text = ''
      ${lib.optionalString (cfg.minIntervalSec != null) ''
        if [ -e ${stamp} ] && [ $(($(date +%s) - $(stat -c %Y ${stamp}))) -lt ${toString cfg.minIntervalSec} ]; then
          echo "last success is under ${toString cfg.minIntervalSec}s old; skipping"
          exit 1
        fi
      ''}
      ${lib.optionalString (cfg.awsProfile != null) ''
        umask 077
        if ! ${aws} configure export-credentials --profile ${cfg.awsProfile} --format env-no-export >"$RUNTIME_DIRECTORY/aws.env"; then
          echo "no live AWS login for ${cfg.awsProfile}; skipping until: aws sso login --profile ${cfg.awsProfile}"
          exit 1
        fi
      ''}
    '';
  };

  backupStatus = pkgs.writeShellApplication {
    name = "backup-status";
    runtimeInputs = [
      pkgs.coreutils
      pkgs.systemd
    ];
    text = ''
      # backup-status [--login]: exit 0 when healthy. --login stays quiet inside tmux unless unhealthy.
      login=0
      [ "''${1:-}" = "--login" ] && login=1

      ago() {
        if [ "$1" -ge 86400 ]; then
          echo "$(($1 / 86400))d$(($1 % 86400 / 3600))h ago"
        elif [ "$1" -ge 3600 ]; then
          echo "$(($1 / 3600))h$(($1 % 3600 / 60))m ago"
        else
          echo "$(($1 / 60))m ago"
        fi
      }

      problems=()
      if [ -e ${stamp} ]; then
        age=$(($(date +%s) - $(stat -c %Y ${stamp})))
        last=$(ago "$age")
        [ "$age" -gt ${toString cfg.staleAfterSec} ] && problems+=("last successful backup $last")
      else
        last=never
        problems+=("no successful backup recorded")
      fi
      units=(${lib.concatStringsSep " " units})
      for unit in "''${units[@]}"; do
        result=$(systemctl --user show "$unit.service" -p Result --value)
        # exec-condition: a tick skipped by the once-a-day/no-login gate; staleness covers long gaps.
        case "$result" in
          success | exec-condition) ;;
          *) problems+=("$unit.service last run: $result") ;;
        esac
        [ "$(systemctl --user is-active "$unit.timer")" = active ] || problems+=("$unit.timer is not active")
      done

      if [ ''${#problems[@]} -eq 0 ]; then
        if [ "$login" = 0 ] || [ -z "''${TMUX:-}" ]; then
          echo "backup: ok, last success $last"
        fi
        exit 0
      fi
      printf '\e[1;31mbackup: NOT HEALTHY\e[0m\n'
      printf '  - %s\n' "''${problems[@]}"
      ${lib.optionalString (cfg.awsProfile != null) ''
        echo "  backups run only with a live AWS login: aws sso login --profile ${cfg.awsProfile}"
      ''}
      echo "  journalctl --user -u ${lib.concatStringsSep " -u " units} -n 50"
      exit 1
    '';
  };
in
{
  options.resticHome = {
    enable = lib.mkEnableOption "restic backups of the home directory to the june-devbox-restic bucket";
    repositoryPath = lib.mkOption {
      type = lib.types.str;
      description = "Path of this host's restic repository inside the bucket.";
    };
    extraPaths = lib.mkOption {
      type = lib.types.listOf lib.types.str;
      default = [ ];
    };
    extraExcludes = lib.mkOption {
      type = lib.types.listOf lib.types.str;
      default = [ ];
    };
    schedule = lib.mkOption {
      type = lib.types.str;
      description = "systemd OnCalendar for the backup timer.";
    };
    minIntervalSec = lib.mkOption {
      type = lib.types.nullOr lib.types.int;
      default = null;
      description = "Skip a timer tick when the last success is younger than this.";
    };
    pruneSchedule = lib.mkOption {
      type = lib.types.nullOr lib.types.str;
      default = null;
      description = "OnCalendar for a separate forget/prune/check job; null prunes after every backup.";
    };
    staleAfterSec = lib.mkOption {
      type = lib.types.int;
      description = "backup-status reports unhealthy when the last success is older than this.";
    };
    awsProfile = lib.mkOption {
      type = lib.types.nullOr lib.types.str;
      default = null;
      description = "AWS profile whose exported credentials the backup uses; null uses the instance role.";
    };
  };

  config = lib.mkIf cfg.enable {
    sops.secrets.restic-password.path = "${config.xdg.configHome}/restic/password";

    home.packages = [ backupStatus ];

    programs.bash.profileExtra = lib.mkAfter ''
      if [[ $- == *i* && -t 1 ]]; then ${lib.getExe backupStatus} --login || true; fi
    '';

    services.restic = {
      enable = true;
      backups = {
        home = {
          inherit repository passwordFile;
          initialize = true;
          paths = [ home ] ++ cfg.extraPaths;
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
          ]
          ++ cfg.extraExcludes;
          extraBackupArgs = [
            "--exclude-caches"
            "--one-file-system"
          ];
          pruneOpts = lib.optionals (!separatePrune) pruneOpts;
          timerConfig = {
            OnCalendar = cfg.schedule;
            RandomizedDelaySec = "10m";
            Persistent = true;
          };
        };
      }
      // lib.optionalAttrs separatePrune {
        prune = {
          inherit repository passwordFile pruneOpts;
          timerConfig = {
            OnCalendar = cfg.pruneSchedule;
            Persistent = true;
          };
        };
      };
    };

    systemd.user.services = {
      restic-backups-home = {
        Unit.After = [ "sops-nix.service" ];
        Service = {
          ExecStartPost = [
            "${pkgs.coreutils}/bin/mkdir -p ${stampDir}"
            "${pkgs.coreutils}/bin/touch ${stamp}"
            # "-": a failed publish must not fail the backup; the stale-backup alarm catches it.
            "-${aws} cloudwatch put-metric-data --region us-west-2 --namespace june/restic --metric-name BackupSucceeded --dimensions Host=%H --value 1"
          ];
        }
        // lib.optionalAttrs (cfg.minIntervalSec != null || cfg.awsProfile != null) {
          ExecCondition = lib.getExe condition;
        }
        // lib.optionalAttrs (cfg.awsProfile != null) {
          EnvironmentFile = "-%t/restic-backups-home/aws.env";
        };
      };
    }
    // lib.optionalAttrs separatePrune {
      restic-backups-prune.Unit.After = [ "sops-nix.service" ];
    };
  };
}
