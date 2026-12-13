{ lib, ... }:
{
  # keqing is a Rockchip RK3588 board: show per-core frequency and temperature, Zram, disk/network IO
  # and systemd state in htop's header instead of the shared layout.
  xdg.configFile."htop/htoprc".source = lib.mkForce ../htop/htoprc-keqing;

  # ha-update (home-assistant/containers) installs to /usr/local/sbin, which Debian leaves off a normal
  # user's PATH.
  home.sessionPath = [ "/usr/local/sbin" ];
}
