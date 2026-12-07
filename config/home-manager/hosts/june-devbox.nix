{
  imports = [ ../restic.nix ];

  resticHome = {
    enable = true;
    repositoryPath = "home";
    schedule = "hourly";
    pruneSchedule = "*-*-* 11:30:00 UTC";
    # Hourly timer + 10m randomized delay + run time, with slack.
    staleAfterSec = 9000;
  };
}
