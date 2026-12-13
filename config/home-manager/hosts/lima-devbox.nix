{ config, ... }:
{
  imports = [
    ../restic.nix
    ../work-secrets.nix
  ];

  # Encrypted to this machine's key only, so the devbox cannot open these backups.
  sops.secrets.restic-password.sopsFile = ../sops/lima-devbox.sops.yaml;

  # Laptop VM: no instance role, so each run borrows the dev-admin SSO login. The timer ticks
  # hourly but runs at most once a day, the first hour a live login exists.
  resticHome = {
    enable = true;
    repositoryPath = "lima-devbox";
    # Holds the jj store for every ~/monorepo-workspaces checkout.
    extraPaths = [ "/workspace" ];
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
