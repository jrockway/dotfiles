#!/bin/bash
# Install ha-update and the container units from this directory
# (/home/jrockway/.dotfiles/home-assistant/containers).
# Safe to re-run after editing a unit or the script.
#   sudo ./install.sh            install files, reload systemd
#   sudo ./install.sh --migrate  also (one time) move the hand-started containers onto the units
set -euo pipefail
cd "$(dirname "$0")"
[ "$(id -u)" = 0 ] || { echo "run with sudo" >&2; exit 1; }
run() { echo "+ $*"; "$@"; }

run install -m 755 ha-update /usr/local/sbin/ha-update
for u in units/*; do run install -m 644 "$u" /etc/systemd/system/; done
run systemctl daemon-reload

# Nightly unattended upgrades are replaced by "check daily, upgrade by hand".
run systemctl disable --now podman-auto-update.timer
run systemctl enable --now ha-update-check.timer
run systemctl enable container-homeassistant.service container-zwavejs.service container-ecowitt2mqtt.service

if [ "${1:-}" = --migrate ]; then
  # zwavejs and ecowitt were started by hand (no restart on boot). Swap them for the units.
  # Images already on disk are reused: nothing is upgraded here.
  run podman rm -f --ignore zwavejs
  run systemctl restart container-zwavejs.service
  for c in $(podman ps -a --filter ancestor=docker.io/bachya/ecowitt2mqtt:latest --format '{{.Names}}') \
           $(podman ps -a --filter ancestor=e71d7bb38442 --format '{{.Names}}'); do
    [ "$c" = ecowitt2mqtt ] || run podman rm -f --ignore "$c"
  done
  run systemctl restart container-ecowitt2mqtt.service
  # Home Assistant: restart once so it runs under the new unit definition now, not at a surprise later.
  run systemctl restart container-homeassistant.service
  run podman image prune -f
fi

echo
/usr/local/sbin/ha-update check
