{ config, pkgs, ... }: {
  age.secrets.transmission.file = ../secrets/transmission.age;

  services.transmission = {
    enable = true;
    group = "data";
    package = pkgs.transmission_4;
    openFirewall = true;
    settings = {
      umask = "002";
      download-dir = "/mnt/data1/downloads/done";
      incomplete-dir = "/mnt/data1/downloads/incomplete";
      ratio-limit-enabled = true;
      ratio-limit = 0.0;
      rpc-authentication-required = true;
      rpc-username = "transmission";
      rpc-whitelist-enabled = false;
      rename-partial-files = false;
      lpd-enabled = true;
    };
    credentialsFile = config.age.secrets.transmission.path;
  };
}
