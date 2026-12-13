{ config, ... }:
# Work secrets, for the machines June works from (june-devbox, lima-devbox). work.sops.yaml is
# encrypted to the jrockway and june_devbox keys only (.sops.yaml).
{
  sops.secrets = {
    # Names Baseten's AWS SSO endpoints; grants no access by itself.
    "aws-config" = {
      sopsFile = ./sops/work.sops.yaml;
      path = "${config.home.homeDirectory}/.aws/config";
    };
    # The beefeater testbed starts a collector only when this file exists (OtelcolStep in
    # run-everything). It holds the Honeycomb API key.
    "otelcol-conf" = {
      sopsFile = ./sops/work.sops.yaml;
      path = "${config.home.homeDirectory}/otelcol.conf.yaml";
    };
  };
}
