{lib, config, pkgs-mine, ...}:
{
  config = let
    naas-port = 2998;
  in {
    archerd.proxy.virtualHosts.naas = {
      host.ts_subdomain = "no";
      extraConfig = ''
        rewrite /no
        '';
      proxy_to.local_port = naas-port;
    };
    archerd.proxy.virtualHosts."8ball-no" = {
      host.pub_subdomain = "8";
      extraConfig = ''
  handle /no {
    reverse_proxy ${config.archerd.proxy.virtualHosts.naas.proxy_to.url}
  }
  templates
  respond "No: {{ (httpInclude \"/no\" | fromJson).reason }}"
        '';
    };

    systemd.services.naas = { # Based off of immich-public-proxy config
      description = "No as a service config";
      after = [ "network.target" ];
      wantedBy = [ "multi-user.target" ];
      environment = {
        PORT = toString naas-port;
      };
      serviceConfig = {
        ExecStart = lib.getExe pkgs-mine.no-as-a-service;
        SyslogIdentifier = "naas";
        User = "naas";
        Group = "naas";
        DynamicUser = true;
        Type = "simple";
        Restart = "on-failure";
        RestartSec = 3;

        # Hardening
        CapabilityBoundingSet = "";
        NoNewPrivileges = true;
        PrivateUsers = true;
        PrivateTmp = true;
        PrivateDevices = true;
        PrivateMounts = true;
        ProtectClock = true;
        ProtectControlGroups = true;
        ProtectHome = true;
        ProtectHostname = true;
        ProtectKernelLogs = true;
        ProtectKernelModules = true;
        ProtectKernelTunables = true;
        RestrictAddressFamilies = [
          "AF_INET"
          "AF_INET6"
          "AF_UNIX"
        ];
        RestrictNamespaces = true;
        RestrictRealtime = true;
        RestrictSUIDSGID = true;
      };
    };
  };
}
