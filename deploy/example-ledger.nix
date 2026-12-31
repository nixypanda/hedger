{
  services.hedger.instances.personal = {
    enable = true;
    port = 8080;
    listenAddress = "127.0.0.1";

    # The backend serves the frontend and API on this loopback port; point an
    # edge proxy at it for TLS and access control. Set this to false when the
    # edge proxy uses Basic Auth or forward auth.
    serviceWorker = true;

    # Optional Host-header allowlist. The host is never used for routing.
    allowedHosts = [ "ledger.example.net" ];

    defaultLedger = "personal";
    ledgers.personal = {
      label = "Personal";
      # The journal path stays a runtime string, outside the Nix store.
      journalPath = "/var/lib/hedger/personal/main.journal";
      # The settings file is owned and edited outside the Nix store.
      configPath = "/var/lib/hedger/personal/settings.yaml";
    };
  };
}
