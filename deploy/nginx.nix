{ self }:
{
  config,
  lib,
  ...
}:

let
  shared = import ./shared.nix { inherit lib; };
  cfg = config.services.hedger;
  enabledInstances = lib.filterAttrs (_: instance: instance.enable) cfg.instances;
  instanceNames = builtins.attrNames enabledInstances;

  hostNameOf =
    instance:
    let
      value = instance.hostName or null;
    in
    if builtins.isString value then value else "";

  legacyFor =
    instance:
    let
      enableACME = instance.enableACME or false;
      forceSSL = instance.forceSSL or false;
      nginxExtraConfig = instance.nginxExtraConfig or "";
    in
    {
      enableACME = if builtins.isBool enableACME then enableACME else false;
      forceSSL = if builtins.isBool forceSSL then forceSSL else false;
      nginxExtraConfig = if builtins.isString nginxExtraConfig then nginxExtraConfig else "";
    };

  nginxHosts = lib.filterAttrs (_: instance: hostNameOf instance != "") enabledInstances;

  nginxVirtualHost =
    instance:
    let
      legacy = legacyFor instance;
    in
    {
      # The backend serves the frontend and API together, so the edge proxy
      # forwards every path unchanged.
      locations."/" = {
        proxyPass = "http://${shared.proxyHost instance.listenAddress}:${toString instance.port}";
        # Write the proxy headers explicitly so Host uses the original authority
        # (including a non-default port) instead of the recommended include's
        # $host, which strips the port.
        recommendedProxySettings = false;
        extraConfig = ''
          proxy_http_version 1.1;
          proxy_set_header Connection "";
          proxy_set_header Host $http_host;
          proxy_set_header X-Real-IP $remote_addr;
          proxy_set_header X-Forwarded-For $proxy_add_x_forwarded_for;
          proxy_set_header X-Forwarded-Proto $scheme;
          proxy_set_header X-Forwarded-Host $http_host;
          proxy_set_header X-Forwarded-Server $hostname;
          proxy_buffering off;
          gzip off;
          proxy_read_timeout 60s;
        '';
      };
    }
    // lib.optionalAttrs legacy.enableACME { enableACME = true; }
    // lib.optionalAttrs legacy.forceSSL { forceSSL = true; }
    // lib.optionalAttrs (legacy.nginxExtraConfig != "") {
      extraConfig = legacy.nginxExtraConfig;
    };

  legacyWarnings =
    lib.concatMap (
      name:
      let
        instance = enabledInstances.${name};
        compatibilityNotice = option: ''
          services.hedger.instances.${name}.${option} is a deprecated nginx
          compatibility option. Migrate to the base module and point your edge
          proxy at the instance's listenAddress and port, or keep using
          hedger.nixosModules.nginx while migrating.
        '';
      in
      lib.optional (instance ? hostName) (compatibilityNotice "hostName")
      ++ lib.optional (instance ? enableACME) (compatibilityNotice "enableACME")
      ++ lib.optional (instance ? forceSSL) (compatibilityNotice "forceSSL")
      ++ lib.optional (instance ? nginxExtraConfig) (compatibilityNotice "nginxExtraConfig")
    ) instanceNames
    ++ lib.optional cfg.openFirewall ''
      services.hedger.openFirewall is a deprecated nginx compatibility option.
      The base module no longer opens any firewall ports; manage ingress at your
      edge proxy or firewall.
    '';
in
{
  key = toString ./nginx.nix;

  imports = [
    (import ./module.nix { inherit self; })
  ];

  options.services.hedger = {
    openFirewall = lib.mkEnableOption "ports 80 and 443 as needed by enabled instances";

    nginxCompat = lib.mkOption {
      type = lib.types.bool;
      default = false;
      internal = true;
      description = "Internal marker set by the nginx compatibility module.";
    };
  };

  config = {
    services.hedger.nginxCompat = true;
    warnings = legacyWarnings;

    assertions = lib.optionals (enabledInstances != { }) [
      {
        assertion = lib.all (
          name:
          let
            instance = enabledInstances.${name};
          in
          hostNameOf instance != ""
          && shared.isToken (hostNameOf instance)
          && builtins.isBool (instance.enableACME or false)
          && builtins.isBool (instance.forceSSL or false)
          && builtins.isString (instance.nginxExtraConfig or "")
          &&
            builtins.removeAttrs instance (shared.coreInstanceFields ++ shared.legacyNginxInstanceFields) == { }
        ) instanceNames;
        message = ''
          services.hedger.instances.<name> under nixosModules.nginx requires a
          non-empty string hostName, boolean enableACME and forceSSL options, a
          string nginxExtraConfig, and no other undeclared options.
        '';
      }
      {
        assertion = lib.allUnique (map (name: hostNameOf enabledInstances.${name}) instanceNames);
        message = "Every enabled services.hedger instance must use a unique hostName.";
      }
    ];

    services.nginx = lib.mkIf (enabledInstances != { }) {
      enable = true;
      recommendedGzipSettings = true;
      recommendedOptimisation = true;
      recommendedProxySettings = true;
      virtualHosts = lib.mapAttrs' (
        _: instance: lib.nameValuePair (hostNameOf instance) (nginxVirtualHost instance)
      ) nginxHosts;
    };

    networking.firewall.allowedTCPPorts = lib.mkIf (cfg.openFirewall && enabledInstances != { }) (
      [ 80 ]
      ++ lib.optional (lib.any (
        instance:
        let
          legacy = legacyFor instance;
        in
        legacy.enableACME || legacy.forceSSL
      ) (lib.attrValues enabledInstances)) 443
    );
  };
}
