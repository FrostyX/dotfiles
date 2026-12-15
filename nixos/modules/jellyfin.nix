{ config, pkgs, ... }: {
  users.groups.data.gid = 1000;

  services.jellyfin = {
    enable = true;
    group = "data";
    openFirewall = true;
  };
}
