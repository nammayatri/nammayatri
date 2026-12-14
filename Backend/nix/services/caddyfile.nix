# Renders a Caddyfile from a `ports` attrset. Pure builtins — no pkgs / no lib
# — so it can be evaluated cheaply via `nix eval --raw`.
#
# The run-mobility-stack-dev preflight passes the resolved ports read from this
# checkout's devbox-registry.json slice:
#
#   nix eval --raw --impure --expr \
#     "import $FLAKE_ROOT/Backend/nix/services/caddyfile.nix { \
#        ports = (builtins.fromJSON (builtins.readFile \"$REGISTRY\")).users.\"$DEVBOX_KEY\".ports; }" \
#     > data/Caddyfile
#
# The Caddyfile provides a single reverse-proxy entry point so developers on
# the devbox (via Tailscale) only need to know one port to reach any backend
# service. Each exposed service is reachable at /<service-name>/* and the
# path prefix is stripped before forwarding (handle_path).
{ ports }:
let
  # Services exposed via the reverse proxy. Path is always /<service-name>;
  # the port is looked up from the same `ports` attrset by key. Keep this
  # list to HTTP-facing services only — skip DBs, Redis, Kafka, metrics
  # endpoints, the internal driver-app port, gRPC ports, etc.
  exposedServices = [
    "rider-app"
    "dynamic-offer-driver-app"
    "beckn-gateway"
    "mock-registry"
    "location-tracking-service"
    "notification-service"
    "mock-server"
    "mock-fcm"
    "mock-sms"
    "mock-idfy"
    "mock-google"
    "test-context-api"
    "metabase"
    "victoria-metrics"
    "db-manager-frontend"
    "db-manager-backend"
  ];

  caddyPort = ports.caddy-reverse-proxy or (throw "caddy-reverse-proxy port not defined in ports.nix");

  routeBlock = svc:
    if ports ? ${svc}
    then
      let
        addr = "127.0.0.1:${toString ports.${svc}}";
        proxy =
          if svc == "db-manager-backend"
          then "reverse_proxy ${addr} {\n\t\t\theader_up -Origin\n\t\t}"
          # config.js is written at start-up and carries the API address:
          # browsers must not keep an old one.
          else if svc == "db-manager-frontend"
          then "header /config.js Cache-Control \"no-store\"\n\t\treverse_proxy ${addr}"
          else "reverse_proxy ${addr}";
      in
      "\thandle_path /${svc}/* {\n\t\t${proxy}\n\t}\n"
    else
    # builtins.trace prints to stderr at eval time, mirroring the old
    # `echo "  WARN: skipping $svc — not in ports file" >&2`.
      builtins.trace "build-caddyfile: skipping ${svc} — not in ports file" "";

  routes = builtins.concatStringsSep "" (map routeBlock exposedServices);

  # The control centre is a Vite dev server, which serves only the full path
  # the browser uses (its CC_BASE). So unlike the routes above, nothing is
  # stripped: on a dev-box the path is put back together with the prefix that
  # hopper's gateway and the front desk took off (CC_PREFIX, the caddy
  # process's env; empty locally). Vite answers only known hosts, hence
  # Host: localhost.
  controlCentreRoute =
    if ports ? control-centre
    then
      "\thandle /control-centre {\n\t\tredir control-centre/ 308\n\t}\n"
      + "\thandle /control-centre/* {\n\t\trewrite * {$CC_PREFIX}{uri}\n"
      + "\t\treverse_proxy 127.0.0.1:${toString ports.control-centre} {\n\t\t\theader_up Host localhost\n\t\t}\n\t}\n"
    else "";
in
''
  {
  	auto_https off
  	admin off
  }

  http://:${toString caddyPort} {
  	bind 0.0.0.0

  	handle /__caddy_health {
  		respond "ok" 200
  	}

  ${routes}${controlCentreRoute}
  	log {
  		output stderr
  		format console
  	}
  }
''
