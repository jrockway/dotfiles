{
  config,
  lib,
  pkgs,
  ...
}:
let
  cfg = config.homebrewLinux;
  # The default Linux prefix: bottles (prebuilt packages) only work here or in a prefix no longer
  # than it. Root has to create it once; see brew-sync.
  prefix = "/home/linuxbrew/.linuxbrew";
  brewfile = "${config.xdg.configHome}/homebrew/Brewfile";

  brewSync = pkgs.writeShellApplication {
    name = "brew-sync";
    runtimeInputs = [
      pkgs.coreutils
      pkgs.git
      pkgs.openssh
    ];
    text = ''
      # brew-sync: install Homebrew if missing, then make it match ${brewfile}.
      if [ ! -w ${prefix} ]; then
        echo "${prefix} is missing or not writable; create it once with:" >&2
        echo "  sudo install -d -o $(id -un) -g $(id -gn) ${prefix}" >&2
        exit 1
      fi
      # Homebrew finds compilers only in its own bin and /usr/bin, never on PATH, and even its own
      # gcc formula builds against the distro's libc headers. Nix's gcc can't stand in for either.
      if [ ! -x /usr/bin/cc ]; then
        echo "Homebrew needs the distro's compiler and C headers; install them once with:" >&2
        echo "  sudo apt install build-essential" >&2
        exit 1
      fi
      # The private taps clone over ssh (see the insteadOf in git/config).
      if ! ssh-add -l >/dev/null 2>&1; then
        echo "no ssh agent with keys; on june-devbox, open a plain ssh tab first" >&2
        exit 1
      fi
      if [ ! -x ${prefix}/bin/brew ]; then
        git clone https://github.com/Homebrew/brew ${prefix}/Homebrew
        mkdir -p ${prefix}/bin
        ln -s ../Homebrew/bin/brew ${prefix}/bin/brew
        ${prefix}/bin/brew update --force --quiet
      fi
      brew=${prefix}/bin/brew
      ${lib.concatMapStrings (tap: ''
        "$brew" tap ${lib.escapeShellArg tap}
      '') cfg.taps}
      ${lib.concatMapStrings (tap: ''
        "$brew" trust ${lib.escapeShellArg tap}
      '') cfg.trustedTaps}
      "$brew" bundle --file=${brewfile}
    '';
  };
in
{
  options.homebrewLinux = {
    enable = lib.mkEnableOption "Homebrew on Linux, for software only Homebrew packages";
    taps = lib.mkOption {
      type = lib.types.listOf lib.types.str;
      default = [ ];
    };
    trustedTaps = lib.mkOption {
      type = lib.types.listOf lib.types.str;
      default = [ ];
      description = "Third-party taps to `brew trust`; Homebrew won't install from them otherwise.";
    };
    brews = lib.mkOption {
      type = lib.types.listOf lib.types.str;
      default = [ ];
      description = "Formulae for the Brewfile that `brew-sync` applies.";
    };
  };

  config = lib.mkIf cfg.enable {
    home.packages = [ brewSync ];

    xdg.configFile."homebrew/Brewfile".text = lib.concatStrings (
      map (tap: ''tap "${tap}"'' + "\n") cfg.taps ++ map (brew: ''brew "${brew}"'' + "\n") cfg.brews
    );

    # In hm-session-vars.sh, so ssh commands and Claude's shells see brew too. Brew goes last on
    # PATH: nix's go, git, kubectl and friends win over the copies brew pulls in as dependencies.
    home.sessionVariablesExtra = ''
      export HOMEBREW_PREFIX=${prefix}
      export HOMEBREW_CELLAR=${prefix}/Cellar
      export HOMEBREW_REPOSITORY=${prefix}/Homebrew
      case ":$PATH:" in
        *":${prefix}/bin:"*) ;;
        *) export PATH="$PATH:${prefix}/bin:${prefix}/sbin" ;;
      esac
      # k9s finds plugins (b10-k9s-plugins) under $XDG_DATA_DIRS/k9s/plugins.
      case ":''${XDG_DATA_DIRS-}:" in
        *":${prefix}/share:"*) ;;
        *) export XDG_DATA_DIRS="''${XDG_DATA_DIRS:-/usr/local/share:/usr/share}:${prefix}/share" ;;
      esac
    '';

    # rcli's wrapper makes `rcli select --env` set KUBECONFIG in the calling shell.
    # Every cluster `rcli sync` wrote is on KUBECONFIG too, so `kubectl --context <cluster>` works
    # without a select first. ~/.kube/config leads, so `rcli select` and `kubectl config` write there.
    programs.bash.initExtra = lib.mkIf (lib.elem "basetenlabs/tap/rcli" cfg.brews) ''
      if [ -r ${prefix}/opt/rcli/share/rcli/rcli.sh ]; then
        . ${prefix}/opt/rcli/share/rcli/rcli.sh
      fi
      KUBECONFIG=$HOME/.kube/config
      for f in "$HOME"/.rcli/kubeconfig/*/*.yaml; do
        [ -e "$f" ] && KUBECONFIG=$KUBECONFIG:$f
      done
      export KUBECONFIG
    '';

    # Each rcli file names its own cluster as current-context, and the first one on KUBECONFIG
    # wins, so without this a bare `kubectl` talks to whichever cluster sorts first. This
    # placeholder names no real context: bare kubectl errors until `rcli select` picks one.
    home.activation.kubeconfigPlaceholder = lib.mkIf (lib.elem "basetenlabs/tap/rcli" cfg.brews) (
      lib.hm.dag.entryAfter [ "writeBoundary" ] ''
        if [ ! -e "$HOME/.kube/config" ]; then
          run mkdir -p "$HOME/.kube"
          run install -m 600 /dev/stdin "$HOME/.kube/config" <<'EOF'
        apiVersion: v1
        kind: Config
        current-context: rcli-select-a-cluster
        EOF
        fi
      ''
    );
  };
}
