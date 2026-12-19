{ config, pkgs, ... }: {
  services.homepage-dashboard = {
    enable = true;
    openFirewall = true;
    listenPort = 8082;
    allowedHosts = "home.abathur.cz";
    settings = {
      title = "Abathur";
      theme = "light";
      color = "white";
      hideVersion = true;
      target = "_self";
    };
    widgets = [
      {
        greeting = {
          text_size = "4xl";
          text = "Abathur";
        };
      }
    ];
    services = [
      {
        # If this host is exposed via CloudFlare Tunnels, don't forget to
        # add a "Published application route" for every new service here.
        # CloudFlare -> Zero Trust -> Networks -> Connectors
        # -> Cloudflare Tunnels
        Services = [
          { Transmission = { href = "https://transmission.abathur.cz"; }; }
          { Syncthing = { href = "#"; }; }
          { NextCloud = { href = "https://nextcloud.abathur.cz"; }; }
          { Cockpit = { href = "#"; }; }
          { Kuma = { href = "https://kuma.abathur.cz"; }; }
          { "Home Assistant" = { href = "http://fizzlebang:8123"; }; }
          { NAS = { href = "https://192.168.1.192:9443"; }; }
        ];
      }
      {
        Arrr = [
          {
            Jellyfin = {
              href = "https://jellyfin.abathur.cz";
              description = "Player";
            };
          }
          {
            Radarr = {
              href = "https://radarr.abathur.cz";
              description = "Movies";
            };
          }
          {
            Sonarr = {
              href = "https://sonarr.abathur.cz";
              description = "TV Shows";
            };
          }
          {
            Lidarr = {
              href = "https://lidarr.abathur.cz";
              description = "Music";
            };
          }
          {
            Bazarr = {
              href = "https://bazarr.abathur.cz";
              description = "Subtitles";
            };
          }
          {
            Prowlarr = {
              href = "https://prowlarr.abathur.cz";
              description = "Trackers";
            };
          }
        ];
      }
    ];
  };
}
