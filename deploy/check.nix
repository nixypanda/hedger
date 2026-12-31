{
  self,
  nixpkgs,
  system,
}:
let
  pkgs = import nixpkgs { inherit system; };
  inherit (pkgs) lib;
  evalConfig = import (nixpkgs + "/nixos/lib/eval-config.nix");
  shared = import ./shared.nix { inherit lib; };
  hostParityFixture = builtins.fromJSON (builtins.readFile ../backend/test/fixtures/host-parity.json);

  commonModule = {
    system.stateVersion = "26.11";
    fileSystems."/" = {
      device = "/dev/sda1";
      fsType = "ext4";
    };
    boot.loader.grub.enable = true;
    boot.loader.grub.devices = [ "/dev/sda" ];
  };

  mkConfig =
    modules:
    evalConfig {
      system = "x86_64-linux";
      modules = [ commonModule ] ++ modules;
    };

  personalLedger = {
    label = "Personal";
    journalPath = "/var/lib/hedger/personal/main.journal";
    configPath = "/var/lib/hedger/personal/settings.yaml";
  };

  baseInstance = {
    enable = true;
    port = 8080;
    listenAddress = "127.0.0.1";
    serviceWorker = false;
    allowedHosts = hostParityFixture.validAllowedHosts;
    defaultLedger = "personal";
    ledgers.personal = personalLedger;
  };

  instanceModule = name: instance: {
    services.hedger.instances.${name} = instance;
  };

  expectTrue = label: condition: if condition then [ ] else [ label ];

  expectAllValid =
    label: predicate: values:
    let
      rejected = builtins.filter (value: !(predicate value)) values;
    in
    if rejected == [ ] then [ ] else [ "${label}: rejected valid values ${builtins.toJSON rejected}" ];

  expectAllInvalid =
    label: predicate: values:
    let
      accepted = builtins.filter predicate values;
    in
    if accepted == [ ] then
      [ ]
    else
      [ "${label}: accepted invalid values ${builtins.toJSON accepted}" ];

  hostParityChecks =
    expectAllValid "host parity: valid allowedHosts accepted" shared.validAllowedHost
      hostParityFixture.validAllowedHosts
    ++
      expectAllInvalid "host parity: invalid allowedHosts rejected" shared.validAllowedHost
        hostParityFixture.invalidAllowedHosts
    ++
      expectAllValid "host parity: valid listenAddresses accepted" shared.validListenAddress
        hostParityFixture.validListenAddresses
    ++
      expectAllInvalid "host parity: invalid listenAddresses rejected" shared.validListenAddress
        hostParityFixture.invalidListenAddresses;

  expectEqual =
    label: actual: expected:
    if actual == expected then
      [ ]
    else
      [
        "${label}: expected ${builtins.toJSON expected}, got ${builtins.toJSON actual}"
      ];

  failedAssertions =
    config:
    map (assertion: assertion.message) (
      builtins.filter (assertion: !assertion.assertion) config.config.assertions
    );

  expectFailedMessage =
    label: needle: config:
    let
      messages = failedAssertions config;
    in
    if lib.any (message: lib.hasInfix needle message) messages then
      [ ]
    else
      [
        "${label}: expected a failed assertion containing ${builtins.toJSON needle}; got ${builtins.toJSON messages}"
      ];

  expectFailedMessageCount =
    label: needle: minimum: config:
    let
      messages = failedAssertions config;
      count = builtins.length (lib.filter (message: lib.hasInfix needle message) messages);
    in
    if count >= minimum then
      [ ]
    else
      [
        "${label}: expected at least ${toString minimum} failed assertions containing ${builtins.toJSON needle}; got ${toString count} in ${builtins.toJSON messages}"
      ];

  expectEvalFails =
    label: config:
    let
      result = builtins.tryEval (builtins.deepSeq config.config.system.build.toplevel.drvPath true);
    in
    if result.success then [ "${label}: expected evaluation to fail but it succeeded" ] else [ ];

  expectToplevelEvaluates =
    label: config:
    if config.config.system.build.toplevel.drvPath != "" then
      [ ]
    else
      [ "${label}: toplevel drvPath was empty" ];

  findConfigDerivation =
    name: triggers:
    lib.findFirst (trigger: builtins.isAttrs trigger && (trigger.name or "") == name) null triggers;

  # Positive base evaluation using deploy/example-ledger.nix.
  exampleConfig = mkConfig [
    self.nixosModules.default
    ./example-ledger.nix
  ];

  # Positive base evaluation with explicit settings, including the JSON shape.
  baseConfig = mkConfig [
    self.nixosModules.default
    (instanceModule "personal" baseInstance)
  ];

  baseService = baseConfig.config.systemd.services.hedger-personal;
  baseFrontendPackage = baseConfig.config.services.hedger.frontendPackage;
  baseFrontendRoot = "${baseFrontendPackage}/share/hedger";
  baseFrontendRootText = builtins.unsafeDiscardStringContext baseFrontendRoot;
  baseConfigDerivation = findConfigDerivation "hedger-personal.json" baseService.restartTriggers;

  baseJsonChecks =
    if baseConfigDerivation == null then
      [ "base config: missing hedger-personal.json restart trigger" ]
    else
      let
        jsonText = builtins.unsafeDiscardStringContext baseConfigDerivation.text;
        json = builtins.fromJSON jsonText;
      in
      expectEqual "base config: top-level keys" (builtins.attrNames json) [
        "defaultLedger"
        "frontend"
        "ledgers"
        "server"
        "version"
      ]
      ++ expectEqual "base config: version" json.version 3
      ++ expectEqual "base config: server" json.server {
        listenAddress = "127.0.0.1";
        port = 8080;
      }
      ++ expectEqual "base config: frontend" json.frontend {
        root = baseFrontendRootText;
        serviceWorker = false;
        inherit (baseInstance) allowedHosts;
      }
      ++ expectEqual "base config: defaultLedger" json.defaultLedger "personal"
      ++ expectEqual "base config: ledgers" json.ledgers [
        {
          id = "personal";
          label = "Personal";
          journalPath = "/var/lib/hedger/personal/main.journal";
          configPath = "/var/lib/hedger/personal/settings.yaml";
        }
      ];

  baseChecks =
    expectTrue "base: service generated" (baseConfig.config.systemd.services ? hedger-personal)
    ++ expectTrue "base: service user generated" (baseConfig.config.users.users ? hedger-personal)
    ++ expectTrue "base: nginx not enabled" (baseConfig.config.services.nginx.enable == false)
    ++ expectTrue "base: nginx has no hedger virtual host" (
      !(baseConfig.config.services.nginx.virtualHosts ? "ledger.example.net")
    )
    ++ expectTrue "base: firewall does not open port 80" (
      !(builtins.elem 80 baseConfig.config.networking.firewall.allowedTCPPorts)
    )
    ++ expectTrue "base: firewall does not open port 443" (
      !(builtins.elem 443 baseConfig.config.networking.firewall.allowedTCPPorts)
    )
    ++ baseJsonChecks
    ++ expectTrue "base: ReadOnlyPaths includes frontend root" (
      builtins.elem baseFrontendRootText (
        map builtins.unsafeDiscardStringContext baseService.serviceConfig.ReadOnlyPaths
      )
    )
    ++ expectTrue "base: restartTriggers includes frontend package" (
      lib.any (
        trigger:
        builtins.isAttrs trigger
        &&
          builtins.unsafeDiscardStringContext (toString trigger)
          == builtins.unsafeDiscardStringContext (toString baseFrontendPackage)
      ) baseService.restartTriggers
    )
    ++ expectToplevelEvaluates "base: toplevel evaluates" baseConfig;

  exampleChecks =
    expectToplevelEvaluates "example-ledger.nix: toplevel evaluates" exampleConfig
    ++
      expectEqual "example-ledger.nix: configured host allowlist"
        exampleConfig.config.services.hedger.instances.personal.allowedHosts
        [ "ledger.example.net" ];

  # Minimal instance: only enable and ledgers, checking all generated defaults.
  minimalConfig = mkConfig [
    self.nixosModules.default
    {
      services.hedger.instances.minimal = {
        enable = true;
        ledgers.personal = {
          journalPath = "/var/lib/hedger/personal/main.journal";
          configPath = "/var/lib/hedger/personal/settings.yaml";
        };
      };
    }
  ];

  minimalService = minimalConfig.config.systemd.services.hedger-minimal;
  minimalFrontendPackage = minimalConfig.config.services.hedger.frontendPackage;
  minimalFrontendRootText = builtins.unsafeDiscardStringContext "${minimalFrontendPackage}/share/hedger";
  minimalConfigDerivation = findConfigDerivation "hedger-minimal.json" minimalService.restartTriggers;

  minimalChecks =
    if minimalConfigDerivation == null then
      [ "minimal config: missing hedger-minimal.json restart trigger" ]
    else
      let
        jsonText = builtins.unsafeDiscardStringContext minimalConfigDerivation.text;
        json = builtins.fromJSON jsonText;
      in
      expectEqual "minimal config: top-level keys" (builtins.attrNames json) [
        "defaultLedger"
        "frontend"
        "ledgers"
        "server"
        "version"
      ]
      ++ expectEqual "minimal config: defaults server" json.server {
        listenAddress = "127.0.0.1";
        port = 8080;
      }
      ++ expectEqual "minimal config: defaults frontend" json.frontend {
        root = minimalFrontendRootText;
        serviceWorker = true;
        allowedHosts = [ ];
      }
      ++ expectEqual "minimal config: defaultLedger" json.defaultLedger null
      ++ expectEqual "minimal config: ledgers" json.ledgers [
        {
          id = "personal";
          label = "personal";
          journalPath = "/var/lib/hedger/personal/main.journal";
          configPath = "/var/lib/hedger/personal/settings.yaml";
        }
      ]
      ++ expectToplevelEvaluates "minimal: toplevel evaluates" minimalConfig;

  baseLegacyConfig = mkConfig [
    self.nixosModules.default
    (instanceModule "personal" (
      baseInstance
      // {
        hostName = "legacy.example.net";
        enableACME = true;
        forceSSL = true;
        nginxExtraConfig = "# legacy";
      }
    ))
  ];

  baseUnknownConfig = mkConfig [
    self.nixosModules.default
    (instanceModule "personal" (baseInstance // { unknownOption = true; }))
  ];

  baseOpenFirewallConfig = mkConfig [
    self.nixosModules.default
    { services.hedger.openFirewall = true; }
  ];

  baseNegativeChecks =
    expectFailedMessage "base legacy options rejected" "unsupported options" baseLegacyConfig
    ++ expectFailedMessage "base legacy options mention hostName" "hostName" baseLegacyConfig
    ++
      expectFailedMessage "base unknown instance option rejected" "unsupported options"
        baseUnknownConfig
    ++ expectEvalFails "base openFirewall option is absent" baseOpenFirewallConfig
    ++ expectEvalFails "base rejects non-boolean serviceWorker" (mkConfig [
      self.nixosModules.default
      (instanceModule "personal" (baseInstance // { serviceWorker = "yes"; }))
    ]);

  compatModule = {
    security.acme.acceptTerms = true;
    services.hedger = {
      openFirewall = true;
      instances = {
        personal = {
          enable = true;
          hostName = "ledger.example.net";
          enableACME = true;
          forceSSL = true;
          nginxExtraConfig = "# extra";
          port = 8081;
          defaultLedger = "personal";
          ledgers.personal = personalLedger;
        };
        v6 = {
          enable = true;
          hostName = "v6.example.net";
          listenAddress = "::1";
          port = 8082;
          ledgers.personal = personalLedger;
        };
        hostname = {
          enable = true;
          hostName = "hostname.example.net";
          listenAddress = "localhost";
          port = 8087;
          ledgers.personal = personalLedger;
        };
        wildcard = {
          enable = true;
          hostName = "wildcard.example.net";
          listenAddress = "*";
          port = 8083;
          ledgers.personal = personalLedger;
        };
        wildcard4 = {
          enable = true;
          hostName = "wildcard4.example.net";
          listenAddress = "0.0.0.0";
          port = 8084;
          ledgers.personal = personalLedger;
        };
        wildcard6 = {
          enable = true;
          hostName = "wildcard6.example.net";
          listenAddress = "::";
          port = 8085;
          ledgers.personal = personalLedger;
        };
        bare6 = {
          enable = true;
          hostName = "bare6.example.net";
          listenAddress = "2001:db8::1";
          port = 8086;
          ledgers.personal = personalLedger;
        };
      };
    };
  };

  compatConfig = mkConfig [
    self.nixosModules.nginx
    compatModule
  ];

  compatWithBaseConfig = mkConfig [
    self.nixosModules.default
    self.nixosModules.nginx
    compatModule
  ];

  compatVhosts = compatConfig.config.services.nginx.virtualHosts;
  compatLocation = compatVhosts."ledger.example.net".locations."/";
  compatLocationExtra = compatLocation.extraConfig;
  compatWarnings = lib.concatStringsSep "\n" compatConfig.config.warnings;

  compatChecks =
    expectToplevelEvaluates "compat: toplevel evaluates" compatConfig
    ++ expectToplevelEvaluates "compat with base: toplevel evaluates" compatWithBaseConfig
    ++ expectTrue "compat: nginx enabled" compatConfig.config.services.nginx.enable
    ++ expectTrue "compat with base: nginx enabled" compatWithBaseConfig.config.services.nginx.enable
    ++
      expectEqual "compat: virtual hosts" (lib.sort builtins.lessThan (builtins.attrNames compatVhosts))
        [
          "bare6.example.net"
          "hostname.example.net"
          "ledger.example.net"
          "v6.example.net"
          "wildcard.example.net"
          "wildcard4.example.net"
          "wildcard6.example.net"
        ]
    ++ expectEqual "compat with base: same virtual hosts" (lib.sort builtins.lessThan (
      builtins.attrNames compatWithBaseConfig.config.services.nginx.virtualHosts
    )) (lib.sort builtins.lessThan (builtins.attrNames compatVhosts))
    ++ expectEqual "compat: ACME enabled" compatVhosts."ledger.example.net".enableACME true
    ++ expectEqual "compat: forceSSL enabled" compatVhosts."ledger.example.net".forceSSL true
    ++
      expectEqual "compat: extraConfig preserved" compatVhosts."ledger.example.net".extraConfig
        "# extra"
    ++ expectTrue "compat: firewall opens 80 and 443" (
      builtins.elem 80 compatConfig.config.networking.firewall.allowedTCPPorts
      && builtins.elem 443 compatConfig.config.networking.firewall.allowedTCPPorts
      && builtins.length compatConfig.config.networking.firewall.allowedTCPPorts == 2
    )
    ++ expectEqual "compat: proxy pass default" compatLocation.proxyPass "http://127.0.0.1:8081"
    ++
      expectEqual "compat: proxy pass loopback IPv6 listenAddress"
        compatVhosts."v6.example.net".locations."/".proxyPass
        "http://[::1]:8082"
    ++
      expectEqual "compat: proxy pass wildcard"
        compatVhosts."wildcard.example.net".locations."/".proxyPass
        "http://127.0.0.1:8083"
    ++
      expectEqual "compat: proxy pass IPv4 wildcard"
        compatVhosts."wildcard4.example.net".locations."/".proxyPass
        "http://127.0.0.1:8084"
    ++
      expectEqual "compat: proxy pass IPv6 wildcard"
        compatVhosts."wildcard6.example.net".locations."/".proxyPass
        "http://[::1]:8085"
    ++
      expectEqual "compat: proxy pass bare IPv6" compatVhosts."bare6.example.net".locations."/".proxyPass
        "http://[2001:db8::1]:8086"
    ++
      expectEqual "compat: proxy pass hostname listenAddress"
        compatVhosts."hostname.example.net".locations."/".proxyPass
        "http://localhost:8087"
    ++
      expectEqual "compat: location disables recommended proxy include"
        compatLocation.recommendedProxySettings
        false
    ++ expectTrue "compat: explicit Host uses $http_host" (
      lib.hasInfix "proxy_set_header Host $http_host;" compatLocationExtra
    )
    ++ expectTrue "compat: no conflicting $host header in location" (
      !(lib.hasInfix "proxy_set_header Host $host;" compatLocationExtra)
    )
    ++ expectTrue "compat: SSE buffering disabled" (
      lib.hasInfix "proxy_buffering off;" compatLocationExtra
    )
    ++ expectTrue "compat: SSE compression disabled" (lib.hasInfix "gzip off;" compatLocationExtra)
    ++ expectTrue "compat: SSE read timeout configured" (
      lib.hasInfix "proxy_read_timeout 60s;" compatLocationExtra
    )
    ++ expectTrue "compat: same proxy config when imported with base" (
      compatWithBaseConfig.config.services.nginx.virtualHosts."ledger.example.net".locations."/".proxyPass
      == compatLocation.proxyPass
      &&
        compatWithBaseConfig.config.services.nginx.virtualHosts."ledger.example.net".locations."/".extraConfig
        == compatLocationExtra
    )
    ++ expectTrue "compat: hostName warning emitted" (lib.hasInfix "hostName" compatWarnings)
    ++ expectTrue "compat: enableACME warning emitted" (lib.hasInfix "enableACME" compatWarnings)
    ++ expectTrue "compat: forceSSL warning emitted" (lib.hasInfix "forceSSL" compatWarnings)
    ++ expectTrue "compat: nginxExtraConfig warning emitted" (
      lib.hasInfix "nginxExtraConfig" compatWarnings
    )
    ++ expectTrue "compat: openFirewall warning emitted" (lib.hasInfix "openFirewall" compatWarnings)
    ++ expectTrue "compat: warnings mention deprecation" (lib.hasInfix "deprecated" compatWarnings);

  compatFirewall80Config = mkConfig [
    self.nixosModules.nginx
    {
      services.hedger = {
        openFirewall = true;
        instances = {
          personal = {
            enable = true;
            hostName = "plain.example.net";
            port = 8090;
            ledgers.personal = personalLedger;
          };
        };
      };
    }
  ];

  compatNoFirewallConfig = mkConfig [
    self.nixosModules.nginx
    {
      services.hedger.instances = {
        personal = {
          enable = true;
          hostName = "nofw.example.net";
          port = 8091;
          ledgers.personal = personalLedger;
        };
      };
    }
  ];

  compatFirewallChecks =
    expectTrue "compat: openFirewall without ACME opens only 80" (
      compatFirewall80Config.config.networking.firewall.allowedTCPPorts == [ 80 ]
    )
    ++ expectTrue "compat: default does not open firewall" (
      compatNoFirewallConfig.config.networking.firewall.allowedTCPPorts == [ ]
    )
    ++
      expectEqual "compat: ACME and forceSSL default off"
        {
          enableACME =
            compatNoFirewallConfig.config.services.nginx.virtualHosts."nofw.example.net".enableACME;
          forceSSL = compatNoFirewallConfig.config.services.nginx.virtualHosts."nofw.example.net".forceSSL;
        }
        {
          enableACME = false;
          forceSSL = false;
        };

  invalidListenAddresses = [
    ""
    "   "
    "\t"
    "127.0.0.999"
    "127.000.0.1"
    "http://127.0.0.1"
    "[::1]"
    "*4"
    "*6"
    "!4"
    ":::"
  ];

  invalidListenAddressConfig = mkConfig [
    self.nixosModules.default
    {
      services.hedger.instances = lib.listToAttrs (
        lib.imap0 (
          index: address:
          lib.nameValuePair "badaddr${toString index}" (
            baseInstance
            // {
              listenAddress = address;
              port = 8100 + index;
            }
          )
        ) invalidListenAddresses
      );
    }
  ];

  invalidAllowedHosts = [
    " "
    "bad host"
    "ledger.example.net:0"
    "ledger.example.net:65536"
    "ledger.example.net:abc"
    "ledger.example.net:080"
    "ledger.example.net:00080"
    "[::1"
    "[::1]:"
    "[::1]:0"
    "[::1]:080"
    "[::1]x"
    "::1"
    "host/path"
    "host:"
    ":443"
    "-bad.example"
    "bad-.example"
    "foo..bar"
    "foo."
    "127.000.0.1"
    "127.0.0.256"
    "1.2.3"
    "127.0.0.1:8080:90"
    "[1:2:3:4:5:6::192.168.1.1]"
    "[1.2.3.4::]"
    "[1::2::3]"
    "[1.2.3.4:5::6]"
    "[1:2:3:4:5:6:7:192.168.1.1]"
    "[::ffff:192.168.001.1]"
    "[::ffff:192.168.1.256]"
    "[::ffff:192.168.1.1]:080"
    "[:::1]"
    "[::1]]"
    "[]"
  ];

  invalidAllowedHostsConfig = mkConfig [
    self.nixosModules.default
    {
      services.hedger.instances = lib.listToAttrs (
        lib.imap0 (
          index: host:
          lib.nameValuePair "badhost${toString index}" (
            baseInstance
            // {
              allowedHosts = [ host ];
              port = 8150 + index;
            }
          )
        ) invalidAllowedHosts
      );
    }
  ];

  negativeValidationChecks =
    expectFailedMessageCount "invalid listenAddress rejected" "listenAddress"
      (builtins.length invalidListenAddresses)
      invalidListenAddressConfig
    ++
      expectFailedMessageCount "invalid allowedHosts rejected" "allowedHosts"
        (builtins.length invalidAllowedHosts)
        invalidAllowedHostsConfig
    ++ expectFailedMessage "duplicate dataDir rejected" "unique dataDir" (mkConfig [
      self.nixosModules.default
      {
        services.hedger.instances = {
          alpha = baseInstance // {
            port = 8160;
            dataDir = "/var/lib/hedger/shared";
          };
          beta = baseInstance // {
            port = 8161;
            dataDir = "/var/lib/hedger/shared";
          };
        };
      }
    ])
    ++ expectFailedMessage "invalid instance name rejected" "instance names" (mkConfig [
      self.nixosModules.default
      {
        services.hedger.instances = {
          Bad = baseInstance // {
            port = 8162;
          };
        };
      }
    ])
    ++ expectFailedMessage "invalid ledger ID rejected" "ledger IDs" (mkConfig [
      self.nixosModules.default
      (instanceModule "personal" (
        baseInstance
        // {
          defaultLedger = null;
          ledgers = {
            Bad = personalLedger;
          };
        }
      ))
    ])
    ++ expectFailedMessage "relative journalPath rejected" "journalPath" (mkConfig [
      self.nixosModules.default
      (instanceModule "personal" (
        baseInstance
        // {
          ledgers.personal = personalLedger // {
            journalPath = "relative.journal";
          };
        }
      ))
    ])
    ++ expectFailedMessage "relative configPath rejected" "configPath" (mkConfig [
      self.nixosModules.default
      (instanceModule "personal" (
        baseInstance
        // {
          ledgers.personal = personalLedger // {
            configPath = "relative.yaml";
          };
        }
      ))
    ])
    ++ expectFailedMessage "blank ledger label rejected" "labels" (mkConfig [
      self.nixosModules.default
      (instanceModule "personal" (
        baseInstance
        // {
          ledgers.personal = personalLedger // {
            label = "   ";
          };
        }
      ))
    ])
    ++ expectFailedMessage "missing defaultLedger rejected" "defaultLedger" (mkConfig [
      self.nixosModules.default
      (instanceModule "personal" (baseInstance // { defaultLedger = "missing"; }))
    ])
    ++ expectFailedMessage "empty ledger catalog rejected" "at least one ledger" (mkConfig [
      self.nixosModules.default
      (instanceModule "personal" (
        baseInstance
        // {
          defaultLedger = null;
          ledgers = { };
        }
      ))
    ]);

  compatDuplicatePortsConfig = mkConfig [
    self.nixosModules.nginx
    {
      services.hedger.instances = {
        one = {
          enable = true;
          hostName = "one.example.net";
          port = 8300;
          ledgers.personal = personalLedger;
        };
        two = {
          enable = true;
          hostName = "two.example.net";
          port = 8300;
          ledgers.personal = personalLedger;
        };
      };
    }
  ];

  compatDuplicateHostsConfig = mkConfig [
    self.nixosModules.nginx
    {
      services.hedger.instances = {
        one = {
          enable = true;
          hostName = "dup.example.net";
          port = 8301;
          ledgers.personal = personalLedger;
        };
        two = {
          enable = true;
          hostName = "dup.example.net";
          port = 8302;
          ledgers.personal = personalLedger;
        };
      };
    }
  ];

  compatValidationChecks =
    expectFailedMessage "compat duplicate ports rejected" "unique port" compatDuplicatePortsConfig
    ++
      expectFailedMessage "compat duplicate hostNames rejected" "unique hostName"
        compatDuplicateHostsConfig
    ++ expectFailedMessage "compat missing hostName rejected" "hostName" (mkConfig [
      self.nixosModules.nginx
      {
        services.hedger.instances = {
          personal = {
            enable = true;
            port = 8303;
            ledgers.personal = personalLedger;
          };
        };
      }
    ])
    ++ expectFailedMessage "compat boolean enableACME rejected" "enableACME" (mkConfig [
      self.nixosModules.nginx
      {
        services.hedger.instances = {
          personal = {
            enable = true;
            hostName = "acme.example.net";
            enableACME = "yes";
            port = 8304;
            ledgers.personal = personalLedger;
          };
        };
      }
    ])
    ++ expectFailedMessage "compat unknown instance option rejected" "undeclared" (mkConfig [
      self.nixosModules.nginx
      {
        services.hedger.instances = {
          personal = {
            enable = true;
            hostName = "unknown.example.net";
            bogusOption = true;
            port = 8305;
            ledgers.personal = personalLedger;
          };
        };
      }
    ]);

  failures = lib.concatLists [
    baseChecks
    minimalChecks
    exampleChecks
    hostParityChecks
    baseNegativeChecks
    compatChecks
    compatFirewallChecks
    negativeValidationChecks
    compatValidationChecks
  ];
in
if failures == [ ] then
  pkgs.runCommand "hedger-nixos-module-check" { } ''
    touch $out
  ''
else
  throw (
    "Hedger NixOS module checks failed:\n"
    + lib.concatStringsSep "\n" (map (failure: "- " + failure) failures)
  )
