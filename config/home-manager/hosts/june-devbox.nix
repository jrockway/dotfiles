{ config, pkgs, ... }:
{
  imports = [
    ../homebrew.nix
    ../restic.nix
    ../work-secrets.nix
  ];

  # This devbox's backup password lives with the work secrets, out of keqing's reach.
  sops.secrets.restic-password.sopsFile = ../sops/work.sops.yaml;

  # Baseten's private tools ship only as Homebrew formulas (docs/onboarding/setup/machine.md
  # in the monorepo). Run brew-sync after changing these.
  homebrewLinux = {
    enable = true;
    taps = [ "basetenlabs/tap" ];
    trustedTaps = [ "basetenlabs/tap" ];
    brews = [
      "basetenlabs/tap/rcli"
      "basetenlabs/tap/intertubin"
      "basetenlabs/tap/b10-k9s-plugins"
    ];
  };

  # Pacific, where Baseten works and June spends half her time. The system clock and systemd
  # timers stay on UTC.
  home.sessionVariables.TZ = "America/Los_Angeles";

  # C compiler for cgo (go build/test, -race). Lima gets gcc from apt's build-essential;
  # nixpkgs gcc there would shadow it and stop finding apt's /usr/include headers.
  home.packages = [ pkgs.gcc ];

  # mosh can't forward the ssh agent. Interactive shells here use this fixed path instead, and
  # ~/.ssh/rc points it at an ssh login's forwarded agent, so a plain `ssh june-devbox` tab
  # lends the agent to mosh shells, older tmux panes and Claude for as long as it stays open.
  # Interactive only, not home.sessionVariables: sshd runs ~/.ssh/rc through `bash -c`, which
  # sources ~/.bashrc, and the rc needs to see the login's own socket.
  programs.bash.initExtra = ''
    export SSH_AUTH_SOCK=${config.home.homeDirectory}/.ssh/agent.sock
  '';

  # sshd runs this as `bash -c '/bin/sh ~/.ssh/rc'` on every login, before the shell, with
  # SSH_AUTH_SOCK set to the login's own forwarded agent. Its stdout is the session's stdout,
  # so anything printed there breaks rsync, scp and mosh: messages go to stderr only.
  # (Its presence skips sshd's xauth step; nothing here uses X11.)
  # Take over at once when no live agent is linked. Otherwise wait: mosh's setup login forwards
  # an agent too but exits in ~0.3s, and must not replace a live ssh tab's agent.
  # Run by hand (`sh ~/.ssh/rc`), SSH_AUTH_SOCK is the link itself, so instead relink to the
  # newest forwarded agent still around.
  home.file.".ssh/rc".text = ''
    sock=$SSH_AUTH_SOCK
    link=$HOME/.ssh/agent.sock
    if [ "$sock" = "$link" ]; then
      newest=$(ls -t "$HOME"/.ssh/agent/s.*.sshd.* 2>/dev/null | head -n 1)
      if [ -S "$newest" ]; then
        ln -sfn "$newest" "$link" && echo "agent.sock -> $newest" >&2
      else
        echo "no forwarded agent here; open a plain ssh june-devbox tab first" >&2
      fi
    elif [ -n "$sock" ]; then
      if [ ! -S "$link" ]; then
        ln -sfn "$sock" "$link"
      else
        (sleep 3 && [ -S "$sock" ] && ln -sfn "$sock" "$link") </dev/null >/dev/null 2>&1 &
      fi
    fi
  '';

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
