{
  config,
  lib,
  pkgs,
  unstable,
  sops-nix,
  truss,
  jlog,
  username,
  ...
}:
let
  darwin = pkgs.stdenv.isDarwin;
  emacs = if darwin then pkgs.emacs else pkgs.emacs-nox;

  # 1Password's ssh agent socket on the Mac. $HOME is left for the shell that reads it to expand.
  onePasswordAgentSock = "$HOME/Library/Group Containers/2BUA8C4S2C.com.1password/t/agent.sock";
  # Seconds the pup autostart job waits at login for that socket before starting the VM anyway.
  limaPupAgentWaitSec = 60;
  limactl = "/opt/homebrew/bin/limactl";
  # Plain sh with no store paths, so the launch agent's plist only changes when this text does.
  limaPupStart = ''
    export SSH_AUTH_SOCK="${onePasswordAgentSock}"
    i=0
    while [ ! -S "$SSH_AUTH_SOCK" ] && [ "$i" -lt ${toString limaPupAgentWaitSec} ]; do
      sleep 1
      i=$((i + 1))
    done
    [ -S "$SSH_AUTH_SOCK" ] || echo "no 1Password ssh agent socket after ${toString limaPupAgentWaitSec}s; pup starts without agent forwarding" >&2
    exec ${limactl} start pup --tty=false
  '';

  # mosh 1.4.0 drops SGR 2 (dim), so Claude's grey hint text shows as plain white. The server
  # sends the screen to the client as escape sequences, so both ends need the patch. Backport
  # of upstream PR #1404, still open as of 2026-12-08; drop this once a release includes it.
  mosh = pkgs.mosh.overrideAttrs (old: {
    patches = (old.patches or [ ]) ++ [ ./mosh/faint-sgr2.patch ];
  });

  # htop draws grey text as colour 8. Under a direct-colour terminfo (tmux-direct, kitty-direct)
  # colour numbers are RGB values, so that grey comes out as #000008, black on a dark background.
  # Run it under the matching 256-colour entry, where 8 is the palette's bright black: tmux-direct
  # -> tmux-256color, kitty-direct -> kitty (there is no kitty-256color).
  htop = pkgs.symlinkJoin {
    name = "htop-${pkgs.htop.version}";
    paths = [
      pkgs.htop
      pkgs.htop.man
    ];
    nativeBuildInputs = [ pkgs.makeWrapper ];
    postBuild = ''
      wrapProgram $out/bin/htop --run '
        case "$TERM" in
          *-direct)
            for t in "''${TERM%-direct}-256color" "''${TERM%-direct}" xterm-256color; do
              if ${lib.getExe' pkgs.ncurses "tput"} -T "$t" colors >/dev/null 2>&1; then
                export TERM="$t"
                break
              fi
            done
            ;;
        esac'
    '';
  };

  # Global Claude Code settings that nix owns — permissions, auto-mode classifier
  # rules, hooks, spinner, statusline — generated to a JSON file and merged into
  # the (mutable) ~/.claude/settings.json by home.activation.claudeMergeSettings.
  claudeSettings = (pkgs.formats.json { }).generate "claude-settings.json" {
    permissions = import ./claude/permissions.nix;
    autoMode = import ./claude/auto-mode.nix;
    inherit (import ./claude/spinner.nix) spinnerVerbs spinnerTipsOverride;
    # home.file links the script into ~/.claude; this key is what makes Claude
    # Code run it. Set by hand in settings.json it stays behind on the machine
    # it was typed on.
    statusLine = {
      type = "command";
      command = ''sh "$HOME/.claude/statusline-command.sh"'';
    };
    # The login shell is zsh; Claude runs commands under bash instead.
    # CLAUDE_CODE_SHELL picks the Bash tool's shell, but the system prompt's
    # "Shell:" line and hook commands read $SHELL, so set both.
    env = {
      CLAUDE_CODE_SHELL = "${pkgs.bashInteractive}/bin/bash";
      SHELL = "${pkgs.bashInteractive}/bin/bash";
    };
    hooks = {
      # Tell Claude which jj workspace the session is operating on; sessions
      # start in /workspace (shared memory) but often work elsewhere.
      UserPromptSubmit = [
        {
          hooks = [
            {
              type = "command";
              command = ''sh "$HOME/.claude/jj-workspace-hook.sh"'';
            }
          ];
        }
      ];
    };
  };
in
{
  imports = [ sops-nix.homeManagerModules.sops ];

  # Home Manager needs a bit of information about you and the paths it should
  # manage.
  home.username = username;
  home.homeDirectory = if darwin then "/Users/" + username else "/home/" + username;

  # This value determines the Home Manager release that your configuration is
  # compatible with. This helps avoid breakage when a new Home Manager release
  # introduces backwards incompatible changes.
  #
  # You should not change this value, even if you update Home Manager. If you do
  # want to update the value, then make sure to first check the Home Manager
  # release notes.
  home.stateVersion = "24.11"; # Please read the comment before changing.

  home.packages = [
    pkgs.aspell
    pkgs.aspellDicts.en
    pkgs.basedpyright
    pkgs.bashInteractive
    pkgs.bat
    pkgs.bazel-watcher
    pkgs.bazelisk
    pkgs.bc
    pkgs.buf
    pkgs.buildifier
    pkgs.cfssl
    # tmux popup over the running Claude Code sessions (prefix-a in tmux.conf).
    (pkgs.writeShellApplication {
      name = "claude-sessions";
      runtimeInputs = [
        pkgs.coreutils
        pkgs.gawk
        pkgs.gnugrep
        pkgs.gnused
        pkgs.jq
        config.programs.fzf.package
        config.programs.tmux.package
      ];
      text = builtins.readFile ./tmux/claude-sessions.sh;
    })
    # Saves what runs in every tmux tab before a tmux restart or a reboot, and
    # writes ~/restore-session-<timestamp>/restore.sh to bring it back.
    (pkgs.writeShellApplication {
      name = "save-tmux-claudes";
      runtimeInputs = [
        pkgs.coreutils
        pkgs.gawk
        pkgs.gnugrep
        pkgs.jq
        pkgs.procps
        config.programs.tmux.package
      ];
      text = builtins.readFile ./tmux/save-tmux-claudes.sh;
    })
    pkgs.coreutils-full
    pkgs.curl
    pkgs.deno
    pkgs.devcontainer
    pkgs.devpod
    pkgs.dig
    pkgs.doctl
    pkgs.erofs-utils
    pkgs.esbuild
    pkgs.fd
    # ffmpeg and sox come from unstable, not pkgs: claude-code (unstable) exports
    # LD_LIBRARY_PATH=<its alsa-lib> for voice mode, so anything linking libasound
    # that runs under Claude Code must share unstable's glibc or it fails to start.
    unstable.ffmpeg
    pkgs.file
    pkgs.fluxcd
    pkgs.gh
    pkgs.git-crypt
    pkgs.gitFull
    pkgs.gnumake
    #pkgs.go
    unstable.go_1_27
    pkgs.google-cloud-sdk
    pkgs.gopls
    pkgs.gotestsum
    pkgs.grafana
    pkgs.grafana-loki
    pkgs.graphviz-nox
    pkgs.grpc-health-probe
    pkgs.grpcurl
    pkgs.hdf5
    pkgs.helmfile
    pkgs.hey
    htop
    pkgs.hugo
    pkgs.inetutils
    pkgs.iosevka-bin
    pkgs.iperf3
    pkgs.istioctl
    pkgs.jdk
    jlog
    pkgs.jq
    pkgs.jsonnet
    pkgs.jsonnet-language-server
    pkgs.jujutsu
    pkgs.k3d
    pkgs.k6
    pkgs.kind
    pkgs.krew
    pkgs.kubeconform
    pkgs.kubectl
    pkgs.kubectx
    pkgs.kubernetes-helm
    pkgs.kubeseal
    pkgs.kustomize
    pkgs.kyverno
    pkgs.less
    pkgs.mcp-grafana
    pkgs.mg
    (lib.lowPrio pkgs.minikube)
    pkgs.mitmproxy
    # pkgs.moon
    # Client on the Mac, mosh-server on the devbox (started over ssh, no daemon).
    mosh
    pkgs.mqttui
    pkgs.mtr
    pkgs.ncurses
    pkgs.nginxMainline
    pkgs.nix-output-monitor
    pkgs.nixd
    pkgs.nixfmt
    pkgs.nixos-rebuild
    pkgs.prettier
    pkgs.nodejs_22
    pkgs.nvd
    (pkgs.writeShellApplication {
      name = "hm-preview";
      runtimeInputs = [
        pkgs.nix
        pkgs.nvd
      ];
      text = ''
        # Show what `nh home switch` would change, without activating. Builds the
        # configuration nh picks: <user>@<host> when the flake has one, else <user>.
        #   hm-preview                # current working tree
        #   hm-preview <git-ref>      # a ref in ~/.dotfiles (e.g. master, origin/master)
        #   hm-preview <flakeref>     # any flakeref (contains / : or .)
        flake_dir="$HOME/.dotfiles/config/home-manager"
        user="$(whoami)"
        host="$(uname -n)"

        case "$#" in
          0) ref="$flake_dir" ;;
          1)
            arg="$1"
            if [[ "$arg" == *:* || "$arg" == */* || "$arg" == .* ]]; then
              ref="$arg"
            else
              ref="git+file://$HOME/.dotfiles?dir=config/home-manager&ref=$arg"
            fi
            ;;
          *) echo "usage: hm-preview [git-ref|flakeref]" >&2; exit 2 ;;
        esac

        if [[ "$ref" != *"#"* ]]; then
          config="$(nix eval --raw "$ref#homeConfigurations" \
            --apply "cs: if cs ? \"$user@$host\" then \"$user@$host\" else \"$user\"")"
          ref="$ref#homeConfigurations.\"$config\".activationPackage"
        fi

        current="$HOME/.local/state/nix/profiles/home-manager"
        echo "==> Building: $ref"
        new="$(nix build --no-link --print-out-paths "$ref")"

        if [ "$(readlink -f "$current")" = "$new" ]; then
          echo "==> No changes."
          exit 0
        fi

        echo
        echo "==> Package changes (nvd):"
        nvd diff "$current" "$new"

        echo
        echo "==> Closure size delta:"
        nix --extra-experimental-features nix-command store diff-closures "$current" "$new"
      '';
    })
    pkgs.openssl
    pkgs.opentelemetry-collector-contrib
    # The beefeater testbed spawns a binary literally named `otelcol`
    # (OtelcolStep in run-everything); contrib ships as `otelcol-contrib`.
    (pkgs.writeShellScriptBin "otelcol" ''exec ${pkgs.opentelemetry-collector-contrib}/bin/otelcol-contrib "$@"'')
    pkgs.otel-desktop-viewer
    pkgs.postgresql17Packages.wal2json
    pkgs.postgresql_17
    pkgs.procps
    pkgs.prometheus
    pkgs.prometheus-nginxlog-exporter
    pkgs.prometheus-node-exporter
    unstable.proto
    pkgs.python314
    pkgs.qmk
    pkgs.rancher
    pkgs.remarshal
    pkgs.ripgrep
    pkgs.skopeo
    pkgs.socat
    pkgs.sops
    unstable.sox
    pkgs.ssh-to-age
    pkgs.ssm-session-manager-plugin
    pkgs.stress-ng
    pkgs.termcap
    pkgs.terraform
    pkgs.texinfoInteractive
    pkgs.tinygo
    pkgs.tmux-mem-cpu-load
    truss
    pkgs.typescript-language-server
    pkgs.units
    pkgs.universal-ctags
    pkgs.uv
    pkgs.vscode-langservers-extracted
    pkgs.vue-language-server
    pkgs.wget
    pkgs.websocat
    pkgs.yaml-language-server
    pkgs.yq
  ]
  ++ [
    (pkgs.writeShellScriptBin "bazel" "exec -a $0 ${pkgs.bazelisk}/bin/bazelisk $@")
    (pkgs.writeShellScriptBin "fdfind" "exec -a $0 ${pkgs.fd}/bin/fd $@")
    (pkgs.writeShellApplication {
      name = "gencert";
      runtimeInputs = [ pkgs.cfssl ];
      text = ''exec cfssl gencert -config "$HOME/.ca/ca-config.json" -ca "$HOME/.ca/ca.pem" -ca-key "$HOME/.ca/ca-key.pem" "$@"'';
    })
  ]
  ++ (
    if darwin then
      [ ]
    else
      [
        pkgs.envoy-bin
        # The Mac's limactl comes from Homebrew (the lima-pup launch agent runs it by path).
        # nixpkgs' limactl wrapper puts its own QEMU and virtiofsd on PATH.
        pkgs.lima
        pkgs.lm_sensors
        pkgs.nixos-install-tools
        pkgs.tinymembench
      ]
  );

  home.file = {
    ".aspell.en.prepl".source = ./aspell/aspell.en.prepl;
    ".aspell.en.pws".source = ./aspell/aspell.en.pws;
    ".bazelrc".source = ./bazel/bazelrc;
    ".emacs".source = ./emacs/emacs;
    ".jq".source = ./jq/jq;
    ".claude/statusline-command.sh".source = ./claude/statusline-command.sh;
    ".claude/jj-workspace-hook.sh".source = ./claude/jj-workspace-hook.sh;
    ".claude/commands/workspace.md".source = ./claude/commands/workspace.md;
    ".claude/commands/workspace-tab.md".source = ./claude/commands/workspace-tab.md;
    ".ca" = {
      source = ./ca;
      recursive = true;
    };
    ".terminfo" = lib.mkIf (!darwin) {
      source = "${pkgs.kitty.terminfo}/share/terminfo";
    };
  };

  # Merge the nix-managed global Claude settings into ~/.claude/settings.json.
  # settings.json is deliberately left mutable (not a store symlink) so /model,
  # /fast and the theme toggle keep persisting; this only rewrites the keys in
  # claudeSettings (permissions, autoMode, env, hooks, spinnerVerbs,
  # spinnerTipsOverride, statusLine) and preserves every other key.
  home.activation.claudeMergeSettings = lib.hm.dag.entryAfter [ "writeBoundary" ] ''
    settings="$HOME/.claude/settings.json"
    $DRY_RUN_CMD mkdir -p "$HOME/.claude"
    existing="$([ -f "$settings" ] && cat "$settings" || echo '{}')"
    tmp="$(mktemp)"
    if printf '%s' "$existing" | ${pkgs.jq}/bin/jq -s '.[0] * .[1]' - ${claudeSettings} > "$tmp"; then
      $DRY_RUN_CMD mv $VERBOSE_ARG "$tmp" "$settings"
    else
      echo "claudeMergeSettings: jq merge failed; leaving $settings unchanged" >&2
      rm -f "$tmp"
    fi
  '';

  xdg.configFile = {
    # Not ~/.htoprc: htop opens that with O_NOFOLLOW, so a store symlink there is silently ignored.
    "htop/htoprc".source = ./htop/htoprc;
    "jj/config.toml".source = ./jj/config.toml;
    "kitty".source = ./kitty;
    "git".source = ./git;
  }
  // (
    if darwin then
      {
        "lima/pup.yaml".source = ./lima/pup.yaml;
      }
    else
      { }
  );

  home.sessionVariables = {
    EDITOR = pkgs.lib.getBin (
      pkgs.writeShellScript "emacsclient" ''
        exec ${config.programs.emacs.finalPackage}/bin/emacsclient -a ''' -t $@
      ''
    );
    TERMINFO = "$HOME/.nix-profile/lib/terminfo";
    XCURSOR_SIZE = "16";
    # proto ignores plugins and settings from untrusted .prototools; the monorepo's registers
    # golangci-lint and protoc and turns on auto-install. Covers jj workspaces added later too.
    PROTO_TRUSTED_PATHS = "/workspace:$HOME/monorepo-workspaces";
    # Where June lives; hosts override it. Only shells and what they start: the system clock stays.
    TZ = lib.mkDefault "America/New_York";
  }
  // (
    if !darwin then
      {
        LOCALE_ARCHIVE = "${pkgs.glibcLocales}/lib/locale/locale-archive";
        # nix glibc's built-in TZDIR is its own (empty) share/zoneinfo, so
        # named zones like TZ=America/Los_Angeles silently fall back to UTC.
        TZDIR = "${pkgs.tzdata}/share/zoneinfo";
      }
    else
      {
        SSH_AUTH_SOCK = onePasswordAgentSock;
      }
  );

  # Start the pup Lima VM at login. Not `limactl autostart enable`: Lima's host agent opens the
  # ssh connection that every later `limactl shell` reuses, and agent forwarding is decided when
  # that connection is made. launchd jobs don't get the SSH_AUTH_SOCK above, so the VM came up
  # forwarding an agent with no keys. This job sets it and waits for 1Password to create the
  # socket. If pup forwards no keys anyway: limactl stop pup && limactl start pup from a shell.
  launchd.agents.lima-pup = lib.mkIf darwin {
    enable = true;
    config = {
      ProgramArguments = [
        "/bin/sh"
        "-c"
        limaPupStart
      ];
      EnvironmentVariables.PATH = "/opt/homebrew/bin:/usr/bin:/bin:/usr/sbin:/sbin";
      RunAtLoad = true;
      # One-shot: limactl exits once the VM is up and leaves its host agent running. Without
      # this, launchd kills the host agent, and with it the VM, when the job exits.
      AbandonProcessGroup = true;
      ProcessType = "Background";
      StandardOutPath = "${config.home.homeDirectory}/Library/Logs/lima-pup-autostart.log";
      StandardErrorPath = "${config.home.homeDirectory}/Library/Logs/lima-pup-autostart.log";
    };
  };

  home.sessionPath = [
    "$HOME/bin"
    "$HOME/go/bin"
    "$HOME/.krew/bin"
    "$HOME/.local/bin"
    "$HOME/.dotfiles/bin"
    "$HOME/.proto/bin"
    "/usr/local"
    "/usr/local/scripts"
    "/sbin"
    "/usr/sbin"
  ];

  # Let Home Manager install and manage itself.
  programs = {
    home-manager.enable = true;

    awscli.enable = true;

    bash = {
      enable = true;
      enableCompletion = true;
      historyFileSize = 100000;
      historySize = 10000;
      bashrcExtra = builtins.readFile ./bash/bashrc;
      initExtra = ''
        source ${pkgs.complete-alias}/bin/complete_alias
      ''
      + builtins.readFile ./bash/bashrc.interactive;
      profileExtra = builtins.readFile ./bash/bash_profile;
      logoutExtra = builtins.readFile ./bash/bash_logout;
      shellAliases = {
        cover = "go test -coverprofile=cover.out -covermode=atomic";
        coverall = "go test -coverprofile=cover.out ./... -covermode=atomic -coverpkg=./...";
        coverreport = "go tool cover -html cover.out -o cover.html && serveme cover.html";
        kctx = "kubectx";
        kns = "kubens";
        k = "kubectl";
        pctx = "pachctl config set active-context";
        gaz = "bazel run //:gazelle";
        bdf = "bazel run //:buildifier";
        master = "jj bookmark move --to=@ master";
        main = "jj bookmark move --to=@ main";
        h = "history";
        ec = "emacsclient -t";
        hms = "nh home switch";
        # The org's per-session default (medium) beats effortLevel in settings.json; the flag beats both.
        claude = "claude --effort xhigh";
      }
      // (
        if darwin then
          {
            emacs = "${config.programs.emacs.finalPackage}/Applications/Emacs.app/Contents/MacOS/Emacs";
          }
        else
          { }
      );
      shellOptions = [
        "cmdhist"
        "checkwinsize"
        "cdable_vars"
        "histappend"
      ];
    };

    direnv = {
      enable = true;
      enableBashIntegration = true;
      nix-direnv.enable = true;
    };

    emacs = {
      enable = true;
      package = emacs;
      extraPackages = e: [
        e.bazel
        e.clang-format
        e.claude-code
        e.consult
        e.consult-dir
        e.corfu
        e.corfu-terminal
        e.deadgrep
        e.dockerfile-mode
        e.editorconfig
        e.fill-column-indicator
        e.format-all
        e.go-mode
        e.graphql-mode
        e.highlight-indentation
        e.jsonnet-mode
        e.kkp
        e.markdown-mode
        # majutsu is only in unstable; build its elisp against our stable emacs
        (unstable.emacsPackagesFor emacs).majutsu
        e.minizinc-mode
        e.nix-mode
        e.powershell
        e.prettier-js
        e.protobuf-mode
        e.quelpa
        e.quelpa-use-package
        e.rainbow-delimiters
        e.scss-mode
        e.terraform-mode
        e.treesit-grammars.with-all-grammars
        e.typescript-mode
        e.use-package
        e.vc-jj
        e.vterm
        e.web-mode
        e.window-number
        e.with-editor
        e.yaml-mode
        e.yasnippet
      ];
    };

    fzf = {
      enable = true;
      enableBashIntegration = true;
      changeDirWidget.command = "fd --type d";
      defaultCommand = "fd --type f";
      tmux.enableShellIntegration = true;
    };

    nh = {
      enable = true;
      flake = "${config.home.homeDirectory}/.config/home-manager";
    };

    tmux = {
      enable = true;
      focusEvents = true;
      extraConfig = builtins.readFile ./tmux/tmux.conf;
    };

    nix-index = {
      enable = true;
      enableBashIntegration = true;
    };

    claude-code = {
      enable = true;
      package = unstable.claude-code;
      context = ./claude/CLAUDE.md;
    };
  };

  services =
    { }
    // (
      if !darwin then
        {
          home-manager.autoExpire = {
            enable = true;
            frequency = "daily";
            timestamp = "-7 days";
            store.cleanup = true;
          };
          emacs = {
            enable = true;
            startWithUserSession = true;
          };
        }
      else
        { }
    );

  sops = {
    age.sshKeyPaths = [ "${config.home.homeDirectory}/.ssh/id_ed25519" ];
    defaultSopsFile = ./sops/secrets.sops.yaml;
    # Every machine's sops file holds only what all of them may read, keqing included. Work
    # secrets live in work-secrets.nix and the homelab CA in hosts/vm.nix, each in its own file
    # with its own recipients (.sops.yaml).
    secrets.test = {
      path = "%r/test.txt";
    };
  };

  fonts.fontconfig = {
    enable = true;
    defaultFonts.monospace = [ "Iosevka-Regular" ];
  };
}
