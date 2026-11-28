{ config, pkgs-unstable, lib, ...}:
{
  options = {
    archerd.homepage-server = lib.mkOption {
      default = "homepage";
      type = lib.types.enum [ "homepage" "dashy" "homer" ];
    };
    archerd.homepage-custom-image = lib.mkOption {
      description = "Path to custom image for homepage dashboard.";
      type = lib.types.nullOr lib.types.path;
      default = null;
    };
  };

  config = {
    services.homer = lib.mkIf (config.archerd.homepage-server == "homer") {
      enable = true;
      # virtualHost.domain = config.server.host;
      virtualHost.domain = "localhost";
      virtualHost.caddy.enable = true;

      settings = {
      };
    };
    services.dashy = lib.mkIf (config.archerd.homepage-server == "dashy") {
      enable = true;
      virtualHost.enableNginx = true;
      # virtualHost.domain = config.server.host;
      virtualHost.domain = "localhost";
      settings = {
      };
    };
    # archerd.homepage-custom-image = true;

    archerd.proxy.virtualHosts."Homepage Dashboard" = lib.mkIf (config.archerd.homepage-server == "homepage") {
      host.ts_subdomain = "lambda1";
      extraConfig = lib.mkIf (config.archerd.homepage-custom-image != null) ''
        handle_path /background.png {
          rewrite ${config.archerd.homepage-custom-image}
          file_server
        }
      '';
      proxy_to.local_port = config.services.homepage-dashboard.listenPort;
    };

    services.homepage-dashboard = lib.mkIf (config.archerd.homepage-server == "homepage") {
      enable = true;

      package = pkgs-unstable.homepage-dashboard; # TODO: remove at 26.11 (upped for customapi info widget)

      openFirewall = false;
      environmentFiles = [];
      allowedHosts = config.archerd.proxy.virtualHosts."Homepage Dashboard".host.url;
      settings = {
        title = "DEF home";
        description = "Testing description";
        # set image above
        background = lib.mkIf (config.archerd.homepage-custom-image != null) "https://${config.archerd.proxy.virtualHosts."Homepage Dashboard".host.url}/background.png";
        theme = "dark";
        color = "stone";
        # color = "green";
        # color = "emerald";
        headerStyle = "boxedWidgets";
        # headerStyle = "underlined";
        language = "en";
        # target options are _blank (new tab), _self (same tab), _top (new window)
        target = "_self";
        quicklaunch = {
          searchDescriptions = false;
          provider = "google";
        };
        # basic = "dot";

        # layouts...
        # layout = {
        #   Developer = {
        #     style = "row";
        #     columns = 4;
        #   };
        # };
      };
      bookmarks = [
        {
          Developer = [
            {
              GitHub = [
                {
                  abbr = "GH";
                  href = "https://github.com/";
                }
              ];
            }
            {
              "NixOS Package Search" = [
                {
                  abbr = "NP";
                  href = "https://search.nixos.org/packages?";
                }
              ];
            }
            {
              "NixOS Option Search" = [
                {
                  abbr = "NO";
                  href = "https://search.nixos.org/options?";
                }
              ];
            }
            {
              "NixOS Wiki" = [
                {
                  abbr = "NW";
                  href = "https://wiki.nixos.org/wiki/";
                }
              ];
            }
            {
              "Home Manager Options" = [
                {
                  abbr = "HM";
                  href = "https://nix-community.github.io/home-manager/options/home-manager/index.html";
                }
              ];
            }
          ];
        }
        {
          Utilities = [
            {
              Tailscale = [
                {
                  abbr = "TS";
                  href = "https://login.tailscale.com/admin/machines";
                }
              ];
            }
            {
              "Hue Control" = [
                {
                  abbr = "HC";
                  href = "https://jakobjfl.github.io/Hue-Browser-Controller/";
                }
              ];
            }
            {
              "World Clock" = [
                {
                  abbr = "WC";
                  href = "https://www.worldtimebuddy.com/";
                }
              ];
            }
          ];
        }
        {
          Entertainment = [
            {
              Cards = [
                {
                  abbr = "HC";
                  href = "https://cardgames.io/hearts/";
                }
              ];
            }
            {
              YouTube = [
                {
                  abbr = "YT";
                  href = "https://youtube.com/";
                }
              ];
            }
            {
              "Disney+" = [
                {
                  abbr = "DP";
                  href = "https://disneyplus.com/";
                }
              ];
            }
            {
              Hulu = [
                {
                  abbr = "HU";
                  href = "https://hulu.com/";
                }
              ];
            }
            {
              "Prime Video" = [
                {
                  abbr = "PV";
                  href = "https://amazon.com/gp/video/storefront";
                }
              ];
            }
          ];
        }
        {
          "Self Host" = lib.mapAttrsToList
            (name: vhost: {
              ${name} = [
                {
                  abbr = vhost.abbr;
                  href =
                    (if vhost.host ? insecure && vhost.host.insecure
                      then "http://" else "https://") + vhost.host.url;
                }
              ];
            })
            (lib.filterAttrs (_: vhost: vhost.abbr != null) config.archerd.proxy.virtualHosts);
        }
      ];
      services = [
        {
          "Services" = [
            {
              "Caddy" =
                {
                  description = "Serves homepage.";
                  widget = {
                    type = "caddy";
                    url = "http://localhost:2019";
                  };
                };
            }
            # TODO: other widgets are immich, jellyfin, tailscale
          ];
        }
      ];
      # widgets are at the top
      widgets = [
        {
          datetime = {
            text_size = "2x1";
            locale = "en-SE";
            format = {
              dateStyle = "short";
              timeStyle = "medium";
              # hourCycle = "h24";
            };
          };
        }
        {
          resources = {
            cpu = true;
            cputemp = true;
            memory = true;
            diskUnits = "bbytes";
            expanded = true;
          };
        }
        {
          resources = {
            diskUnits = "bbytes";
            expanded = true;
            label = "hdd";
            disk = [
              "/"
              "/mnt/hdd"
            ];
          };
        }
        {
          resources = {
            diskUnits = "bbytes";
            expanded = true;
            network = true;
            uptime = true;
          };
        }
        {
          customapi = {
            url = "https://${config.archerd.proxy.virtualHosts.naas.host.url}/";
            icon = "mdi-cancel";
            refreshInterval = 1000*60*10; # 10 min in milliseconds
            mappings = [
              {
                field = "reason";
                label = "";
              }
            ];
          };
        }
        {
          search = {
            provider = "google";
            target = "_blank";
          };
        }
        {
          openmeteo = {
            cache = 5;
            units = "imperial";
            label = "Lake Elsinore";
            latitude = 33.709;
            longitude = -117.304;
          };
        }
        # {
        #   logo = {};
        # }
      ];
      kubernetes = {};
      docker = {};
      customCSS = "";
      customJS = "";
    };
  };
}
