{pkgs-unstable, ...}:
{
  services.plex = {
    enable = false;
  };
  services.jellyfin = {
    enable = true;
    openFirewall = true;
    # user = "archerd";
    # TODO: remove after upgrading to NixOS 26.11
    package = pkgs-unstable.jellyfin;
  };
  archerd.proxy.virtualHosts."Jellyfin" = {
    host.ts_subdomain = "jellyfin";
    proxy_to.local_port = 8096;
    abbr = "JF";
  };
}
