{lib, pkgs, pkgs-unstable, config, ...}@inputs:
{
  options = {
    archerd.immich.public-proxy.enable = lib.mkEnableOption "immich public proxy and corresponding configuration.";
    archerd.immich.public-proxy.upload.enable = lib.mkEnableOption "immich public proxy and corresponding configuration.";
  };

  # TODO: remove in 26.11, this gets the latest ipp module for the upload service.
  disabledModules = [ "services/web-apps/immich-public-proxy.nix" ];
  imports = [ (inputs.inputs.nixpkgs-unstable + /nixos/modules/services/web-apps/immich-public-proxy.nix) ];

  config = {
    services.ente = {
      web = {
        enable = false;
      };
      api = {
        enable = false;
      };
    };

    archerd.proxy.virtualHosts = {
      "Immich Photo Sharing" = lib.mkIf config.archerd.immich.public-proxy.enable {
        host.pub_subdomain = "photos";
        proxy_to.local_port = config.services.immich-public-proxy.port;
      };
      # Could also put this at /upload/ on Immich Photo Sharing, but lack infrastructure.
      "Immich Photo Upload" = lib.mkIf config.archerd.immich.public-proxy.upload.enable {
        host.pub_subdomain = "ipp-up";
        proxy_to.local_port = config.services.immich-public-proxy.upload.port;
      };
      "Immich" = {
        host.ts_subdomain = "immich";
        proxy_to.host_port = config.services.immich.port;
        abbr = "IM";
      };
/** could use something like this to make immich available at the same url
  # Immich Public Proxy paths
  @public path /share /share/*
  handle @public {
    # Your IPP server and port
    reverse_proxy YOUR_SERVER:3000
  }

  # All other paths, require basic auth and send to Immich
  handle {
    basic_auth {
      user password_hash
    }
    # Your Immich server and port
    reverse_proxy YOUR_SERVER:2283
  }
*/
    };
    services.immich = {
      enable = true;
      # TODO: remove after upgrading to NixOS 26.11
      package = pkgs-unstable.immich;

      # This is the tailscale address for lambda1!
      host = config.archerd.server.ip_addr;
      openFirewall = false;

      # null means use any acceleration devices
      accelerationDevices = null;

      machine-learning.enable = true;


      environment = {
        # IMMICH_TRUSTED_PROXIES = lib.strings.concatStringsSep "," [
        #   # must be actual IP addresses
        # ];
      };
      settings = #null
      #/*
      {
        server.externalDomain = lib.mkIf config.archerd.immich.public-proxy.enable "https://${config.archerd.proxy.virtualHosts."Immich Photo Sharing".host.url}/";
        job.videoConversion.concurrency = 3;
        ffmpeg.accel = "nvenc";
      }
      #*/
      ;
    };
    services.immich-public-proxy = {
      enable = config.archerd.immich.public-proxy.enable;
      # TODO: remove after upgrading to NixOS 26.11
      package = pkgs-unstable.immich-public-proxy;
      immichUrl = "http://${config.services.immich.host}:${builtins.toString config.services.immich.port}";
      publicBaseUrl = "https://${config.archerd.proxy.virtualHosts."Immich Photo Sharing".host.url}";
      settings.ipp = {
        singleImageGallery = true;
        uploadUrl = "https://" + config.archerd.proxy.virtualHosts."Immich Photo Upload".host.url;
      };
      upload = {
        enable = true;
        port = 2999;
      };
    };
    # TODO: this should be upstreamed to the nixpkgs module, with appropriate conditionals.
    systemd.services.immich-public-proxy-upload.environment = {
      PUBLIC_BASE_URL = config.services.immich-public-proxy.publicBaseUrl;
    };
    environment.systemPackages = [
      pkgs.immich-go
    ];
  };
}
