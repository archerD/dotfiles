{pkgs, config, ...}:
{
    options = {
    };
    config = let
        port = 3002;
    in {
        services.uptime-kuma = {
            enable = true;
            settings =  {
                PORT = toString port;
            };
        };
        archerd.proxy.virtualHosts."Uptime Kuma" = {
            host.ts_subdomain = "kuma";
            proxy_to.local_port = port;
            abbr = "UK";
        };
    };
}
