# Deployment

Hedger is deployed with Nix. The flake exports:

- `packages.<system>.hedger-backend` — the Haskell server (statically linked
  executable only);
- `packages.<system>.hedger-frontend` — the production PWA in
  `share/hedger/`;
- `nixosModules.default` — the base `services.hedger` NixOS module;
- `nixosModules.nginx` — an optional compatibility module that restores the
  previous module-managed nginx hosting.

The base module runs each deployment instance as a dedicated system user.
`hedger-server` serves both the frontend and the API on one loopback port, so
an edge reverse proxy forwards every path unchanged at `/`. An instance can
list several ledgers. Journal files remain outside the Nix store.

## Topology

```text
browser
  -> edge proxy (TLS, auth, host policy, SSE settings)
     -> hedger-server on 127.0.0.1:<port>
        -> frontend assets, SPA routes, service worker, and /api/v1
```

- **One origin, one port.** The backend serves the frontend, SPA fallback,
  hashed-asset caching, service-worker headers, and `/api/v1` (including SSE)
  together. The edge proxy should forward all paths unchanged and must not split
  `/api` or serve static files itself.
- **The Host header is not used for routing.** Each instance has one origin;
  use a dedicated hostname or port per instance. `allowedHosts` enables
  optional Host-header validation by the backend, and an empty list accepts
  any Host. Entries are ASCII hostnames/dotted IPv4 labels (nonempty labels of
  1–63 characters, total length at most 253, no leading/trailing hyphens) or
  bracketed IPv6 literals, optionally with a `:port` (1–65535), matched
  case-insensitively. Leading zeros are rejected in ports and IPv4 octets (a
  single `0` octet is allowed; port `0` is invalid), and bracketed IPv6 must
  use valid full/compressed/embedded-IPv4 form. The NixOS module validates
  entries and `listenAddress` at evaluation time. An entry with a port requires
  the request's Host to include that port, while an entry without a port
  ignores the request port. Validation applies to static and API routes alike:
  API requests receive the JSON error envelope with code `host_not_allowed`,
  while static requests receive a plain-text `403` (`Host is not allowed.`);
  both still carry `X-Request-ID`. Keep the proxy's original authority (`Host`
  including its port, for example nginx `$http_host`) so port-qualified entries
  work, or align the rewritten Host with the allowlist.
- **Subpath hosting is a non-goal.** Routes, absolute asset and API URLs, the
  runtime config at `/hedger-config.js`, the service worker scope, and API URLs
  all assume the application is mounted at `/`. Use a dedicated hostname or port
  rather than a path prefix.
- **TLS, authentication, and firewall policy belong at the edge.** The backend
  has no authentication. Loopback is not an authentication boundary: any local
  process can connect to `127.0.0.1:<port>`. The default `listenAddress` is
  `127.0.0.1`; the module accepts a whitespace-free hostname, IPv4 dotted
  decimal, bare IPv6 literal (for example `::1` or `::`), or wildcard `*`, and
  rejects bracketed IPv6 (`[::1]`), `*4`/`*6`, leading zeros in IPv4 octets, and
  malformed values. It sets another address only when you opt in for a proxy or
  trusted network. Restrict direct exposure with a firewall. The backend
  listens on TCP via `listenAddress` and `port`; Unix sockets are not supported.
- **SSE needs streaming-friendly proxying.** `/api/v1/ledgers/:id/events`
  sends a heartbeat every 15 seconds. Disable response buffering and
  compression for the stream, set a proxy read timeout above 15 seconds (for
  example 60 seconds), and preserve the `Last-Event-ID` request header and
  event IDs so reconnecting clients can resume. During graceful shutdown the
  backend keeps streams for 10 seconds and then closes them; clients reconnect
  automatically and refresh once the stream returns.
- **Authentication requires `serviceWorker = false`.** Service-worker caching
  can interfere with Basic Auth or forward-auth flows. Set it to `false` for any
  instance behind authentication; the frontend reads the runtime config,
  skips normal service-worker registration, and `/sw.js` serves the cleanup
  worker from `<root>/sw-cleanup.js` to unregister an existing worker while
  clearing `hedger-*` caches during the transition. The Nix frontend package
  includes `sw-cleanup.js`; a custom frontend root without it fails
  configuration/startup when `serviceWorker` is `false`.

## Add the module

```nix
{
  inputs.hedger.url = "github:nixypanda/hedger";
  inputs.hedger.inputs.nixpkgs.follows = "nixpkgs";

  outputs = { nixpkgs, hedger, ... }: {
    nixosConfigurations.homelab = nixpkgs.lib.nixosSystem {
      system = "x86_64-linux";
      modules = [
        hedger.nixosModules.default
        ./hosts/homelab
      ];
    };
  };
}
```

## Configure an instance

Configure named ledgers within an instance:

```nix
{
  services.hedger = {
    instances.personal = {
      enable = true;
      port = 8080;
      listenAddress = "127.0.0.1";
      serviceWorker = true;
      allowedHosts = [ "ledger.example.net" ];
      defaultLedger = "personal";

      ledgers.personal = {
        label = "Personal";
        journalPath = "/var/lib/hedger/personal/main.journal";
        configPath = "/var/lib/hedger/personal/settings.yaml";
      };
      ledgers.business = {
        label = "Business";
        journalPath = "/var/lib/hedger/personal/business/main.journal";
        configPath = "/var/lib/hedger/personal/business/settings.yaml";
      };
    };
  };
}
```

The module creates `/var/lib/hedger/personal` as `root:hedger-personal` with
mode `0750`, and gives the service read-only access to the frontend package,
its data directory, and every configured journal and settings path. Grant that
service user read access to every configured journal, its include tree, and
each referenced settings file. For journals managed by another group, set
`supplementaryGroups` accordingly.

Each ledger references a user-owned version-1 settings file through
`configPath`; display commodity, fiscal year, and investment mappings live in
that file (see [backend.md](backend.md)). The module generates version-3 JSON
configuration, which the backend reads as YAML. The generated file includes a
`frontend` object pointing at `${frontendPackage}/share/hedger` and carrying
`serviceWorker` and `allowedHosts`; only runtime paths, not journal or settings
contents, appear in it. Omit `defaultLedger` to show a ledger picker at the
application root. Visitors can switch ledgers later from Settings.

All ledgers in one instance share its access policy and Unix process. Use
separate instances for ledgers with different audiences. Authentication is a
deployment concern handled by the edge proxy. In-application authentication is
on the roadmap; see [features.md](features.md).

See [`deploy/module.nix`](../deploy/module.nix) for every option and
[`deploy/example-ledger.nix`](../deploy/example-ledger.nix) for a complete
example.

## Edge proxy wiring

Both examples forward every path unchanged to one backend instance, preserve
the Host header, and configure streaming for SSE. Add TLS and authentication at
the edge as needed.

### Caddy

```caddyfile
ledger.example.net {
    reverse_proxy 127.0.0.1:8080 {
        flush_interval -1
        transport http {
            read_timeout 60s
        }
    }

    # Optional authentication. Set serviceWorker = false on the instance.
    # basic_auth {
    #     user $2a$14$REPLACE_WITH_CADDY_HASH_PASSWORD_OUTPUT
    # }
    # Or use forward_auth to delegate authentication.
}
```

Caddy obtains certificates automatically and preserves the incoming Host header
(including its port) by default. `flush_interval -1` disables response buffering
for SSE; the read timeout stays above the 15-second heartbeat. Avoid enabling
compression for the event stream.

### nginx

```nginx
server {
    listen 443 ssl;
    http2 on;
    server_name ledger.example.net;

    ssl_certificate     /var/lib/acme/ledger.example.net/fullchain.pem;
    ssl_certificate_key /var/lib/acme/ledger.example.net/key.pem;

    # Optional authentication. Set serviceWorker = false on the instance.
    # auth_basic "Hedger";
    # auth_basic_user_file /etc/nginx/hedger.htpasswd;
    # Or use auth_request for forward auth.

    location / {
        proxy_pass http://127.0.0.1:8080;
        proxy_http_version 1.1;
        # Use $http_host, not $host: $host strips the port and breaks
        # port-qualified allowedHosts entries such as ledger.example.net:443.
        proxy_set_header Connection "";
        proxy_set_header Host $http_host;
        proxy_set_header X-Real-IP $remote_addr;
        proxy_set_header X-Forwarded-For $proxy_add_x_forwarded_for;
        proxy_set_header X-Forwarded-Proto $scheme;
        proxy_set_header X-Forwarded-Host $http_host;
        proxy_set_header X-Forwarded-Server $hostname;

        # SSE streams: disable buffering/compression, keep the 15s heartbeat
        # alive, and forward Last-Event-ID and other request headers unchanged.
        proxy_buffering off;
        gzip off;
        proxy_read_timeout 60s;
    }
}
```

Do not add `try_files`, a separate `/api` location, or static-file locations:
the backend owns routing, SPA fallback, caching headers, and API errors. If
you authenticate with `auth_basic` or `auth_request`, set `serviceWorker =
false` for the instance.

## Migrating from the nginx-based module

The base module no longer configures nginx or `services.nginx`, and it no
longer exposes `hostName`, `enableACME`, `forceSSL`, `nginxExtraConfig`, or
top-level `openFirewall`. It also no longer requires or validates `hostName`.
Instances now listen on `listenAddress` (default `127.0.0.1`) and serve the
frontend and API together.

If you want the NixOS module to keep managing nginx for you, import the
compatibility module alongside the base module (the compatibility module also
imports the base, and importing both is safe):

```nix
{
  modules = [
    hedger.nixosModules.default
    hedger.nixosModules.nginx
  ];

  services.hedger = {
    openFirewall = true;
    instances.personal = {
      enable = true;
      hostName = "ledger.example.net";
      enableACME = true;
      forceSSL = true;
      nginxExtraConfig = ''
        # Additional virtual-host directives.
      '';
      port = 8080;
      ledgers.personal = {
        journalPath = "/var/lib/hedger/personal/main.journal";
        configPath = "/var/lib/hedger/personal/settings.yaml";
      };
    };
  };
}
```

The compatibility module restores those legacy options and creates a
`services.nginx` virtual host that proxies all paths to the instance backend
port, sending `Host $http_host` explicitly (without the conflicting recommended
proxy header include), disabling buffering and gzip, and using a 60-second read
timeout for SSE. It does not duplicate static serving or `/api` routing in
nginx. Using the
legacy options emits NixOS evaluation deprecation warnings for each compatibility
option (`hostName`, `enableACME`, `forceSSL`, `nginxExtraConfig`, and
`openFirewall`).

The base module also rejects legacy instance fields and unknown options with
evaluation assertions, so remove them or import the compatibility module. If
you manage your own edge proxy instead, remove the legacy options from the
base configuration, point the proxy at `listenAddress:port`, and optionally set
`allowedHosts`. Set `serviceWorker = false` when using Basic Auth or forward
auth. Existing nginx configurations can reduce their virtual host to a single
forwarding location like the example above.

## Automated module check

The flake exposes `checks.<system>.nixos-modules`, a lightweight derivation that
evaluates the NixOS modules without building a full Linux system. It checks the
base module and example config, generated version-3 JSON shape and defaults for
a minimal instance, frontend read-only/restart wiring, absence of
nginx/firewall changes, legacy/unknown option rejection, the nginx compatibility
module both standalone and alongside the base module (proxy/SSE headers and
listen-address rendering, ACME/forceSSL/extraConfig/firewall, deprecation
warnings), `deploy/example-ledger.nix`, and negative/parity validation cases for
listen addresses, allowed hosts (including IPv6 compression, IPv4-embedded, and
leading-zero fixtures), duplicate ports/hostnames/dataDirs, instance/ledger
validation, and option types.

It is part of `nix flake check` (not `just check`, so `just check` stays usable
inside Nix builds). Run it directly with:

```console
just check-nix
# or:
nix build path:.#checks.$(nix eval --raw --impure --expr builtins.currentSystem).nixos-modules
```

## Reloads

The backend reloads each journal automatically when watched files change.
`SIGHUP` explicitly reloads every ledger:

```console
systemctl reload hedger-personal
```

The module wires that to `kill -HUP`. A failed reload keeps serving the last
successful snapshot.

## Operations

```console
systemctl status hedger-personal
systemctl reload hedger-personal
journalctl -u hedger-personal
curl --fail https://ledger.example.net/api/v1/health/ready
```

## Security posture

Each instance runs as its own unprivileged user with a hardened systemd unit:
no capabilities, `ProtectSystem = strict`, a read-only view of its data
directory, frontend package, and journals, private devices and `/tmp`, and
restricted address families and namespaces. It needs only network sockets and
read access to its runtime paths. The service does not add an authentication
boundary: keep the default loopback listener and put TLS and authentication at
the edge proxy.
