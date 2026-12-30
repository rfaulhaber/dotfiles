# Each attribute name is the service's subdomain; oci.nix derives its names,
# scheme and certificate.
let
  base = "192.168.0.";
  pallas = "${base}2";
  atlas = "${base}3";
  vulcan = "${base}105";
in {
  radarr.upstream = "${atlas}:7878";
  sonarr.upstream = "${atlas}:8989";
  lidarr.upstream = "${atlas}:8686";
  slskd.upstream = "${atlas}:5030";
  calibre-web = {
    upstream = "${atlas}:8089";
    displayName = "Calibre-Web";
  };
  bookorbit = {
    upstream = "${atlas}:7352";
    displayName = "BookOrbit";
  };
  jellyfin = {
    upstream = "${vulcan}:8096";
    displayName = "Jellyfin";
  };
  plex = {
    upstream = "${vulcan}:32400";
    displayName = "Plex";
  };
  music.upstream = "${atlas}:4533";
  prowlarr = {
    upstream = "${atlas}:9696";
    displayName = "Prowlarr";
  };
  transmission = {
    upstream = "${atlas}:9091";
    displayName = "Transmission";
  };
  nzbget = {
    upstream = "${atlas}:6789";
    displayName = "Nzbget";
  };
  requestrr.upstream = "${atlas}:4545";
  bazarr.upstream = "${atlas}:6767";
  pihole = {
    upstream = "${pallas}:8085";
    displayName = "Pi-hole";
  };
  tautulli = {
    upstream = "${atlas}:8181";
    displayName = "Tautulli";
  };
  git.upstream = "${atlas}:2835";
  photos.upstream = "${atlas}:2283";
  # TLS terminates on pallas; the hop to atlas:3000 is still plain http.
  grafana.upstream = "${atlas}:3000";
  prometheus.upstream = "${atlas}:9090";
  calibre = {
    upstream = "${atlas}:3229";
    displayName = "Calibre";
    # The Selkies build only serves the desktop UI over https (container
    # 8181); its self-signed cert can't match the IP caddy dials.
    upstreamScheme = "https";
    upstreamTlsInsecure = true;
  };
  seerr = {
    upstream = "${atlas}:5055";
    displayName = "Seerr";
  };
  shelfmark = {
    upstream = "${atlas}:8084";
    displayName = "Shelfmark";
  };
}
