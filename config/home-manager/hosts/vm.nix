{ config, ... }:
{
  # The home k8s cluster's CA, for the cfssl-gen wrapper in home.nix. homelab.sops.yaml is
  # encrypted to the jrockway key only, so keqing and the work devboxes can't read it.
  sops.secrets."ca-key.pem" = {
    sopsFile = ../sops/homelab.sops.yaml;
    path = "${config.home.homeDirectory}/.ca/ca-key.pem";
  };
}
