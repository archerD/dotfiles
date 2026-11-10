{lib, ...}:
let bentopdf_domain = "BentoPDF";
    stirlingpdf_port = 3001;
in {
    # lambda1 specific configuration.
    imports = [
        ./hardware-configuration.nix
        ../server
    ];

    networking.hosts = {
        # force lambda1 through the tailscale network ip address.
        "127.0.0.2" = lib.mkForce [];
        "tailscale0" = ["lambda1"];
    };

    archerd.proxy.virtualHosts.${bentopdf_domain} = {
        # host.pub_subdomain = "pdf";
        host.ts_subdomain = "bentopdf";
    };
    services.bentopdf = {
        enable = true;
        domain = bentopdf_domain;
        caddy.enable = true;
    };
    archerd.proxy.virtualHosts.stirlingpdf = {
        # host.pub_subdomain = "pdf";
        host.ts_subdomain = "stirlingpdf";
        proxy_to.local_port = stirlingpdf_port;
    };
    services.stirling-pdf = {
        enable = true;
        environment = {
            SERVER_HOST="0.0.0.0";
            SERVER_PORT=toString stirlingpdf_port;
        };
    };

    archerd.proxy.enable_test_subdomains = true;

    networking.hostName = "lambda1";

    archerd.secure-boot = false;
}
