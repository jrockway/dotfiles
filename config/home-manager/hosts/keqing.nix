{ lib, ... }:
{
  # keqing is a Rockchip RK3588 board: show per-core frequency and temperature, Zram, disk/network IO
  # and systemd state in htop's header instead of the shared layout.
  xdg.configFile."htop/htoprc".source = lib.mkForce ../htop/htoprc-keqing;
}
