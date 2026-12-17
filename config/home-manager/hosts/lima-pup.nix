{ config, ... }:
{
  imports = [
    ../restic.nix
    ../work-secrets.nix
  ];

  # Encrypted to the jrockway key only, so june-devbox cannot open these backups. It is the
  # password the retired lima-devbox repository in the same bucket used, so that one stays
  # readable too.
  sops.secrets.restic-password.sopsFile = ../sops/lima-pup.sops.yaml;

  # Laptop VM: no instance role, so each run borrows the dev-admin SSO login. The timer ticks
  # hourly but runs at most once a day, the first hour a live login exists.
  resticHome = {
    enable = true;
    repositoryPath = "lima-pup";
    extraExcludes = [
      "${config.home.homeDirectory}/.asdf"
      "${config.home.homeDirectory}/.local/share/uv"
      # id_ed25519 decrypts every sops secret; its copy lives in 1Password.
      "${config.home.homeDirectory}/.ssh"
    ];
    schedule = "hourly";
    minIntervalSec = 20 * 3600;
    staleAfterSec = 2 * 86400;
    awsProfile = "dev-admin";
  };
}
