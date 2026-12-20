{ config, pkgs, ... }:
let
  catppuccin = pkgs.catppuccin.override { themeList = [ "palette" ]; };
  palette = builtins.fromJSON (builtins.readFile
    "${catppuccin}/palette/palette.json");
  mocha = palette.mocha.colors;
  base = mocha.base.rgb;
in {
  services.homepage-dashboard = {
    enable = true;
    openFirewall = true;
    listenPort = 8082;
    allowedHosts = "home.abathur.cz,abathur.cz";
    settings = {
      title = "Abathur";
      theme = "dark";
      color = "slate";
      hideVersion = true;
      target = "_self";
    };
    customCSS = ''
      /* Catppuccin Mocha */
      html.dark {
        --bg-color: ${toString base.r} ${toString base.g} ${toString base.b};
      }

      #inner_wrapper {
        background-color: ${mocha.base.hex};
        color: ${mocha.text.hex};
      }

      .information-widget-greeting span {
        color: ${mocha.blue.hex} !important;
      }

      .services-group h2 {
        color: ${mocha.mauve.hex} !important;
      }

      .service-card {
        background: ${mocha.surface0.hex} !important;
      }

      .service-card:hover {
        background: ${mocha.surface1.hex} !important;
      }

      .service-name {
        color: ${mocha.text.hex} !important;
      }

      .service-description {
        color: ${mocha.subtext1.hex} !important;
      }
    '';
    widgets = [
      {
        logo.icon = "https://i.imgur.com/vQ9Ltjz.png";
      }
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
