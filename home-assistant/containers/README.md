# Home Assistant containers on keqing

Rootful podman containers run by systemd, with updates you are told about and apply on purpose (no
unattended upgrades).

| Container     | Unit                            | Image                                         |
| ------------- | ------------------------------- | --------------------------------------------- |
| homeassistant | container-homeassistant.service | ghcr.io/home-assistant/home-assistant:stable  |
| zwavejs       | container-zwavejs.service       | docker.io/zwavejs/zwave-js-ui:latest          |
| ecowitt2mqtt  | container-ecowitt2mqtt.service  | docker.io/bachya/ecowitt2mqtt:latest          |

All use `--network=host`. mosquitto runs natively (`mosquitto.service`, :1883). Home Assistant's config is
`/home/ha/config`, bind-mounted at `/config`.

## Install

Edit files here, then:

```
sudo ./install.sh
```

It copies `ha-update` to `/usr/local/sbin` and `units/*` to `/etc/systemd/system`, reloads systemd, keeps
`podman-auto-update.timer` disabled, enables the daily `ha-update-check.timer` and the container units, and runs
a check. Installing does not restart running containers. Each unit's `Environment=IMAGE=` line is the single
source of truth for its image; `ha-update` reads it from the installed unit.

## ha-update

```
ha-update                     status (live check as root, cached /var/lib/ha-update/status otherwise)
sudo ha-update check          query registries, update the login message and the MQTT update entities
sudo ha-update upgrade NAME   pull, restart if the image changed, wait for it to come up ("all" for every one)
sudo ha-update upgrade --force NAME   ... even if it won't work with the other side of HA <-> Z-Wave JS
sudo ha-update rollback NAME  go back to the image that ran before the last upgrade
```

The check compares the registry's digest for the tag (anonymous curl + jq) with the local image's
`RepoDigests`, and the running container's image ID with the tagged image ID. Updates show up as:

- the login message `/run/motd.d/ha-update`, present only while an update is pending;
- Home Assistant `update` entities under the device "Container updates", via retained MQTT discovery on
  `homeassistant/update/ha_update_NAME/config`, with state on `ha-update/NAME/state`. There is deliberately no
  `command_topic`, so HA shows no Install button: upgrades happen from the shell. Needs `mosquitto-clients`;
  publishing is skipped silently if `mosquitto_pub` is missing.

An upgrade tags the old image `localhost/ha-update/NAME:previous` (what `rollback` uses) and prunes dangling
images afterwards.

## Home Assistant and Z-Wave JS versions

A new Home Assistant often needs a newer Z-Wave JS server than the zwave-js-ui you run, and upgrading HA first
leaves Z-Wave dead ("Z-Wave JS Server version (...) is incompatible") until zwave-js-ui catches up. Neither
project's docs or release notes say which versions pair up. The rule lives in two constants:

- HA's `homeassistant/components/zwave_js/manifest.json` pins `zwave-js-server-python==X`, whose
  `zwave_js_server/const/__init__.py` has `MIN_SERVER_SCHEMA_VERSION` / `MAX_SERVER_SCHEMA_VERSION`: the
  server API schemas HA accepts.
- zwave-js-ui's `package-lock.json` locks `@zwave-js/server`, whose `src/lib/const.ts` has
  `minSchemaVersion` / `maxSchemaVersion`: the schemas the server speaks.

They work together when the ranges overlap (`Client.connect` in zwave-js-server-python). In practice the
server's minimum is 0, so it comes down to zwave-js-ui's max schema being at least HA's minimum.

`ha-update check` reads both ranges from raw.githubusercontent.com at each release tag (cached per version in
`/var/lib/ha-update/schema/`) and, for a pending HA or zwavejs update:

| Situation | CLI status | Login message | HA update entity |
| --- | --- | --- | --- |
| Works with what the other side runs now | `UPDATE AVAILABLE` | yes | on |
| Works once the other side is upgraded to its latest | `UPDATE AVAILABLE (upgrade zwavejs to X first)` | yes | on, with that as the release summary |
| No published version of the other side works with it yet | `held: needs Z-Wave JS schema A-B; zwavejs X speaks C-D` | no | off |
| Lookup failed (file moved, no network) | `UPDATE AVAILABLE (couldn't check ... compatibility)` | yes | on, with that as the release summary |

`upgrade` processes zwavejs before homeassistant (so `upgrade all` does the right thing) and refuses an
incompatible pair unless given `--force`. A running server's schema range is also in the first message on
its websocket (`ws://localhost:3000`: `minSchemaVersion`, `maxSchemaVersion`).

## Gotchas

- podman here is 4.3 (Debian 12), too old for Quadlet, hence hand-written units (`Type=notify`,
  `--sdnotify=conmon`, `--rm --replace`).
- On podman 4.3, `podman rm --cidfile` does not delete the cidfile, and `podman run --cidfile` exits 125 if the
  file exists. That is why every unit has `ExecStartPre=/bin/rm -f %t/%N.ctr-id`; without it a restart fails.
- `podman-auto-update.timer` used to upgrade Home Assistant nightly without asking (via the
  `io.containers.autoupdate=image` label). `install.sh` keeps it disabled and the label is gone; don't add it
  back.
- If an image is rebuilt under the same version label, the CLI reports UPDATE AVAILABLE (digests differ) but the
  HA entity shows installed == latest.
