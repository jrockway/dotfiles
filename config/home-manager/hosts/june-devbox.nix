{
  imports = [ ../restic.nix ];

  resticHome = {
    enable = true;
    repositoryPath = "home";
    # Holds the jj store for every ~/monorepo-workspaces checkout.
    extraPaths = [ "/workspace" ];
    schedule = "hourly";
    pruneSchedule = "*-*-* 11:30:00 UTC";
    # Hourly timer + 10m randomized delay + run time, with slack.
    staleAfterSec = 9000;
  };
}
