{ config, ... }:
{
  imports = [ ../restic.nix ];

  # mosh can't forward the ssh agent. Every shell here uses this fixed path instead, and
  # ~/.ssh/rc points it at an ssh login's forwarded agent, so a plain `ssh june-devbox` tab
  # lends the agent to mosh shells, older tmux panes and Claude for as long as it stays open.
  home.sessionVariables.SSH_AUTH_SOCK = "${config.home.homeDirectory}/.ssh/agent.sock";

  # sshd runs this with /bin/sh on every login, before the shell, with SSH_AUTH_SOCK set to the
  # login's own forwarded agent. (Its presence skips sshd's xauth step; nothing here uses X11.)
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
        ln -sfn "$newest" "$link" && echo "agent.sock -> $newest"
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
