{ self }:
{
  config,
  lib,
  pkgs,
  ...
}:

let
  shared = import ./shared.nix { inherit lib; };
  cfg = config.services.hedger;
  enabledInstances = lib.filterAttrs (_: instance: instance.enable) cfg.instances;
  instanceNames = builtins.attrNames enabledInstances;
  nginxCompat = config.services.hedger.nginxCompat or false;
  frontendRoot = "${cfg.frontendPackage}/share/hedger";

  ledgerType = lib.types.submodule (
    { name, ... }:
    {
      options = {
        label = lib.mkOption {
          type = lib.types.str;
          default = name;
          description = "Ledger label shown in the selector.";
        };

        journalPath = lib.mkOption {
          type = lib.types.str;
          description = "Absolute runtime path to this ledger's root journal.";
        };

        configPath = lib.mkOption {
          type = lib.types.str;
          description = "Absolute runtime path to this ledger's version-1 settings file.";
        };
      };
    }
  );

  instanceType = lib.types.submodule (
    { name, ... }:
    {
      # The optional nginx compatibility module adds its legacy per-instance
      # options here. The base module rejects unknown fields, so those options
      # stay out of this module's declared option set.
      freeformType = lib.types.attrsOf lib.types.anything;

      options = {
        enable = lib.mkEnableOption "this Hedger deployment instance";

        dataDir = lib.mkOption {
          type = lib.types.str;
          default = "/var/lib/hedger/${name}";
          description = ''
            Runtime directory for this instance. It is created as root-owned and
            readable by the instance's dedicated group.
          '';
        };

        defaultLedger = lib.mkOption {
          type = lib.types.nullOr lib.types.str;
          default = null;
          description = "Optional ledger ID selected at the application root; without one, visitors choose a ledger.";
        };

        ledgers = lib.mkOption {
          type = lib.types.attrsOf ledgerType;
          default = { };
          description = "Named ledgers sharing this instance's access policy.";
        };

        listenAddress = lib.mkOption {
          type = lib.types.str;
          default = "127.0.0.1";
          description = ''
            Address the backend listens on. Keep the loopback default and place
            an edge reverse proxy in front for TLS, authentication, and access
            control; loopback is not an authentication boundary. Set another
            address only when a proxy or trusted network requires it.
          '';
          example = "0.0.0.0";
        };

        port = lib.mkOption {
          type = lib.types.port;
          default = 8080;
          description = "Unique local port for this instance's backend and frontend.";
        };

        serviceWorker = lib.mkOption {
          type = lib.types.bool;
          default = true;
          description = ''
            Whether the frontend registers its service worker. Set this to false
            when the edge proxy uses Basic Auth or forward auth, so cached
            responses cannot bypass or break the auth flow. The frontend's
            cleanup worker unregisters an existing worker and clears its caches
            when this transitions to false.
          '';
        };

        allowedHosts = lib.mkOption {
          type = lib.types.listOf lib.types.str;
          default = [ ];
          description = ''
            Optional allowlist for Host-header validation by the backend. An
            empty list accepts any Host. The host is not used for routing: one
            instance serves its frontend and API together on one origin.
          '';
          example = [ "ledger.example.net" ];
        };

        supplementaryGroups = lib.mkOption {
          type = lib.types.listOf lib.types.str;
          default = [ ];
          description = ''
            Additional groups granted to the dedicated service user. Use this
            when a journal tree is managed outside dataDir by another group.
          '';
        };
      };
    }
  );

  backendConfig =
    name: instance:
    pkgs.writeText "hedger-${name}.json" (
      builtins.toJSON {
        version = 3;
        server = {
          inherit (instance) listenAddress port;
        };
        frontend = {
          root = frontendRoot;
          inherit (instance) serviceWorker allowedHosts;
        };
        inherit (instance) defaultLedger;
        ledgers = lib.mapAttrsToList (id: ledger: {
          inherit id;
          inherit (ledger) label journalPath configPath;
        }) instance.ledgers;
      }
    );

  backendService =
    name: instance:
    lib.nameValuePair (shared.serviceName name) {
      description = "Hedger service for the ${name} instance";
      after = [ "network.target" ];
      wantedBy = [ "multi-user.target" ];

      restartTriggers = [
        cfg.backendPackage
        cfg.frontendPackage
        (backendConfig name instance)
      ];

      serviceConfig = {
        Type = "exec";
        User = shared.serviceUser name;
        Group = shared.serviceUser name;
        SupplementaryGroups = instance.supplementaryGroups;
        WorkingDirectory = instance.dataDir;
        ExecStart = lib.escapeShellArgs [
          "${cfg.backendPackage}/bin/hedger-server"
          "--config"
          (backendConfig name instance)
        ];
        ExecReload = "${pkgs.coreutils}/bin/kill -HUP $MAINPID";
        Restart = "on-failure";
        RestartSec = 5;
        UMask = "0077";

        # The service needs network sockets and read access to its frontend and
        # journals, but no writable filesystem or elevated kernel facilities.
        CapabilityBoundingSet = "";
        LockPersonality = true;
        MemoryDenyWriteExecute = true;
        NoNewPrivileges = true;
        PrivateDevices = true;
        PrivateTmp = true;
        ProtectClock = true;
        ProtectControlGroups = true;
        ProtectHome = true;
        ProtectHostname = true;
        ProtectKernelLogs = true;
        ProtectKernelModules = true;
        ProtectKernelTunables = true;
        ProtectSystem = "strict";
        ReadOnlyPaths = [
          instance.dataDir
          frontendRoot
        ]
        ++ (lib.mapAttrsToList (_: ledger: ledger.journalPath) instance.ledgers)
        ++ (lib.mapAttrsToList (_: ledger: ledger.configPath) instance.ledgers);
        RestrictAddressFamilies = [
          "AF_INET"
          "AF_INET6"
          "AF_UNIX"
        ];
        RestrictNamespaces = true;
        RestrictRealtime = true;
        RestrictSUIDSGID = true;
        SystemCallArchitectures = "native";
      };
    };

  instanceValues = select: map (name: select name enabledInstances.${name}) instanceNames;
in
{
  key = toString ./module.nix;

  options.services.hedger = {
    backendPackage = lib.mkOption {
      type = lib.types.package;
      default = self.packages.${pkgs.system}.hedger-backend;
      defaultText = lib.literalExpression "hedger.packages.\${pkgs.system}.hedger-backend";
      description = "Hedger backend package to deploy.";
    };

    frontendPackage = lib.mkOption {
      type = lib.types.package;
      default = self.packages.${pkgs.system}.hedger-frontend;
      defaultText = lib.literalExpression "hedger.packages.\${pkgs.system}.hedger-frontend";
      description = "Hedger frontend package served by hedger-server.";
    };

    instances = lib.mkOption {
      type = lib.types.attrsOf instanceType;
      default = { };
      description = "Named, isolated Hedger deployments, each with one or more ledgers.";
    };
  };

  config = lib.mkIf (enabledInstances != { }) {
    assertions = [
      {
        assertion = lib.all (name: builtins.match shared.instanceNamePattern name != null) instanceNames;
        message = ''
          services.hedger instance names must start with a lowercase letter,
          contain only lowercase letters, digits, underscores, or hyphens, and
          be no longer than 24 characters.
        '';
      }
      {
        assertion = lib.allUnique (instanceValues (_: instance: instance.port));
        message = "Every enabled services.hedger instance must use a unique port.";
      }
      {
        assertion = lib.allUnique (instanceValues (_: instance: instance.dataDir));
        message = "Every enabled services.hedger instance must use a unique dataDir.";
      }
      {
        assertion =
          nginxCompat
          || lib.all (
            name:
            let
              instance = enabledInstances.${name};
            in
            builtins.removeAttrs instance shared.coreInstanceFields == { }
          ) instanceNames;
        message = ''
          services.hedger instances contain unsupported options. The base module
          no longer provides hostName, enableACME, forceSSL, nginxExtraConfig, or
          top-level openFirewall. Import hedger.nixosModules.nginx for
          module-managed nginx, or wire your own edge proxy to each instance's
          listenAddress and port.
        '';
      }
    ]
    ++ lib.concatMap (
      name:
      let
        instance = enabledInstances.${name};
        ledgerValid =
          id:
          let
            ledger = instance.ledgers.${id};
          in
          builtins.match shared.ledgerIdPattern id != null
          && lib.hasPrefix "/" ledger.journalPath
          && builtins.match ".*[^[:space:]].*" ledger.label != null
          && lib.hasPrefix "/" ledger.configPath;
      in
      [
        {
          assertion = lib.hasPrefix "/" instance.dataDir;
          message = "services.hedger.instances.${name}.dataDir must be an absolute path.";
        }
        {
          assertion = shared.validListenAddress instance.listenAddress;
          message = ''
            services.hedger.instances.${name}.listenAddress must be a non-empty,
            whitespace-free hostname, IPv4 dotted decimal (no leading zeros),
            bare IPv6 literal (for example ::1 or ::; brackets are rejected),
            or the wildcard *. Other wildcard forms are rejected.
          '';
        }
        {
          assertion = shared.validAllowedHosts instance.allowedHosts;
          message = ''
            services.hedger.instances.${name}.allowedHosts entries must be
            ASCII hostnames or IPv4 labels (1-63 characters per label, no
            leading zeros in IPv4 octets) or bracketed IPv6 literals,
            optionally with a :port between 1 and 65535 (no leading zeros),
            and must not contain whitespace or control characters.
          '';
        }
        {
          assertion = instance.ledgers != { };
          message = "services.hedger.instances.${name} requires at least one ledger.";
        }
        {
          assertion =
            instance.defaultLedger == null || builtins.hasAttr instance.defaultLedger instance.ledgers;
          message = "services.hedger.instances.${name}.defaultLedger must name one of its configured ledgers.";
        }
        {
          assertion = lib.all ledgerValid (builtins.attrNames instance.ledgers);
          message = ''
            services.hedger.instances.${name} requires valid ledger IDs,
            absolute journalPath and configPath values, and non-empty labels.
          '';
        }
      ]
    ) instanceNames;

    users.groups = lib.mapAttrs' (
      name: _: lib.nameValuePair (shared.serviceUser name) { }
    ) enabledInstances;

    users.users = lib.mapAttrs' (
      name: instance:
      lib.nameValuePair (shared.serviceUser name) {
        isSystemUser = true;
        group = shared.serviceUser name;
        extraGroups = instance.supplementaryGroups;
        home = instance.dataDir;
      }
    ) enabledInstances;

    systemd.tmpfiles.rules = instanceValues (
      name: instance: "d ${instance.dataDir} 0750 root ${shared.serviceUser name} -"
    );

    systemd.services = lib.mapAttrs' backendService enabledInstances;
  };
}
