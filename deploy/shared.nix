{ lib }:
rec {
  serviceName = name: "hedger-${name}";
  serviceUser = name: "hedger-${name}";

  coreInstanceFields = [
    "enable"
    "dataDir"
    "defaultLedger"
    "ledgers"
    "port"
    "supplementaryGroups"
    "listenAddress"
    "serviceWorker"
    "allowedHosts"
  ];

  legacyNginxInstanceFields = [
    "hostName"
    "enableACME"
    "forceSSL"
    "nginxExtraConfig"
  ];

  instanceNamePattern = "^[a-z][a-z0-9_-]{0,23}$";
  ledgerIdPattern = "^[a-z][a-z0-9-]{0,23}$";

  isToken =
    value:
    builtins.isString value && value != "" && builtins.match ".*[[:space:][:cntrl:]].*" value == null;

  asciiDigitValues = {
    "0" = 0;
    "1" = 1;
    "2" = 2;
    "3" = 3;
    "4" = 4;
    "5" = 5;
    "6" = 6;
    "7" = 7;
    "8" = 8;
    "9" = 9;
  };

  digitValue = character: asciiDigitValues.${character};

  # Parse an ASCII decimal token with no leading zeros. Returns -1 on invalid.
  parseAsciiDecimal =
    raw:
    if builtins.match "^[0-9]+$" raw == null then
      -1
    else if builtins.stringLength raw > 1 && builtins.substring 0 1 raw == "0" then
      -1
    else
      builtins.foldl' (accumulator: character: accumulator * 10 + digitValue character) 0 (
        lib.stringToCharacters raw
      );

  validPortText =
    value:
    builtins.match "^[0-9]{1,5}$" value != null
    && (
      let
        port = parseAsciiDecimal value;
      in
      port >= 1 && port <= 65535
    );

  validIPv4Octet =
    part:
    builtins.match "^[0-9]{1,3}$" part != null
    && (
      let
        octet = parseAsciiDecimal part;
      in
      octet >= 0 && octet <= 255
    );

  validIPv4 =
    value:
    let
      parts = lib.splitString "." value;
    in
    builtins.length parts == 4 && lib.all validIPv4Octet parts;

  validHostName =
    value:
    let
      labels = lib.splitString "." value;
      validLabel =
        label:
        label != ""
        && builtins.stringLength label <= 63
        && builtins.match "^[A-Za-z0-9]([A-Za-z0-9-]*[A-Za-z0-9])?$" label != null;
    in
    value != "" && builtins.stringLength value <= 253 && lib.all validLabel labels;

  validHostOrIPv4 =
    value:
    if builtins.match "^[0-9.]+$" value != null && lib.hasInfix "." value then
      validIPv4 value
    else
      validHostName value;

  validIPv6 =
    raw:
    let
      address = lib.toLower raw;
      sections = lib.splitString "::" address;
      hasDoubleColon = builtins.length sections == 2;
      segmentGroups = segment: if segment == "" then [ ] else lib.splitString ":" segment;
      groups =
        if hasDoubleColon then
          segmentGroups (builtins.elemAt sections 0) ++ segmentGroups (builtins.elemAt sections 1)
        else
          segmentGroups address;
      trailingDoubleColon = hasDoubleColon && builtins.elemAt sections 1 == "";
      groupTotal = builtins.length groups;
      lastIndex = groupTotal - 1;
      lastGroup = if groupTotal > 0 then builtins.elemAt groups lastIndex else "";
      beforeLast = if lastIndex > 0 then lib.take lastIndex groups else [ ];
      validHex = group: builtins.match "^[0-9a-f]{1,4}$" group != null;
      lastIsIpv4 = lib.hasInfix "." lastGroup;
      lastValid = if lastIsIpv4 then validIPv4 lastGroup else validHex lastGroup;
      allGroupsValid =
        if groupTotal == 0 then hasDoubleColon else lib.all validHex beforeLast && lastValid;
      groupCount = if lastIsIpv4 then lastIndex + 2 else groupTotal;
    in
    builtins.match ".*[[:space:][:cntrl:]%].*" address == null
    && builtins.length sections <= 2
    && (groupTotal > 0 || hasDoubleColon)
    && allGroupsValid
    && !(lastIsIpv4 && trailingDoubleColon)
    && (if hasDoubleColon then groupCount < 8 else groupCount == 8);

  validListenAddress =
    value:
    isToken value
    && (
      value == "*"
      || validIPv4 value
      || (lib.hasInfix ":" value && validIPv6 value)
      || (builtins.match "^[0-9.]+$" value == null && validHostName value)
    );

  validBracketedHost =
    raw:
    let
      parts = lib.splitString "]" raw;
    in
    builtins.length parts == 2
    && (
      let
        hostPart = builtins.elemAt parts 0;
        rest = builtins.elemAt parts 1;
        inner = lib.removePrefix "[" hostPart;
      in
      lib.hasPrefix "[" hostPart
      && validIPv6 inner
      && (rest == "" || (lib.hasPrefix ":" rest && validPortText (lib.removePrefix ":" rest)))
    );

  validAllowedHost =
    raw:
    isToken raw
    && builtins.match ".*[/?#@].*" raw == null
    && (
      if lib.hasPrefix "[" raw then
        validBracketedHost raw
      else
        let
          parts = lib.splitString ":" raw;
        in
        if builtins.length parts == 1 then
          validHostOrIPv4 (builtins.elemAt parts 0)
        else if builtins.length parts == 2 then
          validHostOrIPv4 (builtins.elemAt parts 0) && validPortText (builtins.elemAt parts 1)
        else
          false
    );

  validAllowedHosts = hosts: lib.all validAllowedHost hosts;

  # Turn an accepted listen address into a URI authority host for an edge proxy.
  proxyHost =
    address:
    if address == "*" || address == "0.0.0.0" then
      "127.0.0.1"
    else if address == "::" then
      "[::1]"
    else if lib.hasInfix ":" address then
      "[${address}]"
    else
      address;
}
