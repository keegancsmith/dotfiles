{ config, pkgs, nixpkgs, nixpkgs-unstable, lib, ... }: {

  imports = [ ./hardware-configuration.nix ./disk-config.nix ../../lib/cachix.nix ../../lib/packages.nix ];

  boot.loader.efi.canTouchEfiVariables = true;

  # Use the systemd-boot EFI boot loader.
  boot.loader.systemd-boot = {
    enable = true;
    configurationLimit = 10;
    memtest86.enable = true;
  };

  # Memtest86 reported 00099c390160 to 00099d3992b0 as the lowest and highest
  # error address. Reserve that memory to prevent using it.
  boot.kernelParams = [ "memmap=16M$0x99c390000" ];

  # Set your time zone.
  time.timeZone = "Africa/Johannesburg";

  networking = {
    hostName = "habitat";

    useDHCP = false;
    enableIPv6 = false;

    defaultGateway = "192.168.0.1";
    nameservers = [ "1.0.0.2" "1.1.1.2" ];
    interfaces.enp6s0.ipv4.addresses = [{
      address = "192.168.0.10";
      prefixLength = 24;
    }];

    firewall = {
      checkReversePath = "loose";

      # Limit most stuff to tailscale network
      interfaces.tailscale0 = {
        allowedTCPPorts = [
          # Rex login server over the tailnet
          7297

          # rclone webdav port for org-files <-> beorg
          8780

          # synergy
          24800
        ];

        allowedUDPPortRanges = [
          # mosh
          {
            from = 60000;
            to = 60010;
          }
        ];
      };

      interfaces.enp6s0 = {
        allowedTCPPorts = [
          548 # netatalk
          631 # IPP printer
          5353 # mDNS
        ];

        allowedUDPPortRanges = [
          # mosh
          {
            from = 60000;
            to = 60010;
          }
        ];
      };

      interfaces.docker0 = {
        allowedTCPPorts = [
          # Sourcegraph devserver from local Docker containers
          3080 # frontend HTTP / model-provider / MCP endpoints
          3443 # caddy HTTPS
          5050 # local OCI registry
        ];
      };

    };

    hosts = {
      "127.0.0.1" = [
        "bitbucket"
        "sourcegraph"
        "sourcegraph.test"
      ] ++ (map (subdomain: "${subdomain}.sourcegraph.test") [
        "default"
        "tenant1"
        "tenant2"
        "workspaces"
        "releaseoperations"
      ]) ++ (map (subdomain: "${subdomain}.sourcegraphapp.test") [
        "default"
        "tenant1"
        "tenant2"
        "workspaces"
      ]);
      "100.118.21.32" = [ "fa" ];
    };
  };

  # Select internationalisation properties.
  i18n.defaultLocale = "en_US.UTF-8";

  # Enable OpenGL
  hardware.graphics.enable = true;
  hardware.graphics.enable32Bit = true;
  hardware.nvidia = {
    modesetting.enable = true;
    open = false;
    nvidiaSettings = true;
    package = config.boot.kernelPackages.nvidiaPackages.stable;
    forceFullCompositionPipeline = true;
  };

  services.displayManager.defaultSession = "xfce+i3";

  services.xserver = {
    enable = true;

    xkb = {
      layout = "us";
      options = "caps:escape";
    };

    videoDrivers = [ "nvidia" ];

    desktopManager = {
      xterm.enable = false;
      xfce = {
        enable = true;
        noDesktop = true;
        enableXfwm = false;
      };
    };

    windowManager.i3 = {
      enable = true;
      extraPackages = with pkgs; [ rofi dmenu i3status i3lock ];
    };
  };

  # compositor
  services.picom = {
    enable = false;
  };

  # lm_sensors detected kernel modules.
  #   sudo nix-shell -p lm_sensors --run sensors-detect
  #   cat /etc/sysconfig/lm_sensors
  boot.kernelModules = [ "jc42" "nct6775" ];

  # Enable CUPS to print documents.
  services.printing.enable = true;
  services.printing.browsed.enable = false;
  # https://nixos.wiki/wiki/Hardware/Brother
  services.printing.drivers = [
    pkgs.brlaser
    pkgs.brgenml1lpr
    pkgs.brgenml1cupswrapper
  ];
  hardware.printers = {
    ensureDefaultPrinter = "Brother_HL-L2360D_series";
    ensurePrinters = [{
      name = "Brother_HL-L2360D_series";
      description = "Brother HL-L2360D series";
      location = "Harfield Office";
      deviceUri = "socket://192.168.0.120";
      model = "drv:///brlaser.drv/brl2360d.ppd";
      ppdOptions = {
        PageSize = "A4";
        InputSlot = "Auto";
        MediaType = "Stationery";
        cupsPrintQuality = "Normal";
        ColorModel = "Gray";
        Duplex = "DuplexNoTumble";
        OutputBin = "FaceDown";
      };
    }];
  };

  users.users.keegan = {
    isNormalUser = true;
    extraGroups = [ "wheel" "docker" "sound" "plex" "scanner" "lp" ];
  };

  nixpkgs.overlays = [
    (import ../../lib/overlay.nix)
  ];

  # google-chrome is unfree.
  nixpkgs.config.allowUnfree = true;

  # List packages installed in system profile. To search, run:
  # $ nix search wget
  environment.systemPackages = (with pkgs; [
    (writeShellScriptBin "switch" (
      if builtins.elem "work" config.system.nixos.tags
      then "sudo /nix/var/nix/profiles/system/specialisation/personal/bin/switch-to-configuration switch"
      else "sudo /nix/var/nix/profiles/system/bin/switch-to-configuration switch"
    ))
    abiword
    amp-desktop
    avidemux
    btrfs-progs
    bubblewrap
    caffeine-ng
    docker
    docker-credential-helpers
    espeak-ng
    ffmpeg-full
    gcc
    gdb
    gnumake
    gnumeric
    gv
    jellyfin
    jellyfin-web
    kitty
    krita
    lm_sensors
    lsof
    maim
    mpv
    mupdf
    my-bazelisk
    myEmacs
    nmap
    pandoc
    qutebrowser
    rofi-pass
    screenkey
    simple-scan
    simplescreenrecorder
    steam-run
    xautolock
    xclip
    xsel
    xss-lock
  ]) ++ (with (import nixpkgs-unstable { system = "x86_64-linux"; config = { allowUnfree = true; }; }); [
    ghostty
    godot
    google-chrome
    spotify
    volumeicon
    yt-dlp
    zoom-us
  ]);

  fonts.packages = with pkgs; [
    hack-font
    iosevka
    jetbrains-mono
    fira-code
    fira-code-symbols
  ];

  # Needed for nix-direnv. Prevents GC.
  nix.extraOptions = ''
    keep-outputs = true
    keep-derivations = true
    experimental-features = nix-command flakes
  '';
  environment.pathsToLink = [ "/share/nix-direnv" ];

  # set <nixpkgs> on NIX_PATH for users to flake input rather than using
  # channels.
  environment.etc."nix/inputs/nixpkgs".source = nixpkgs.outPath;
  nix.nixPath = [ "/etc/nix/inputs" ];

  # Some programs need SUID wrappers, can be configured further or are
  # started in user sessions.
  programs.mtr.enable = true;
  programs.gnupg.agent = {
    enable = true;
    enableSSHSupport = true;
  };

  programs.neovim.enable = true;
  programs.neovim.viAlias = true;
  programs.neovim.vimAlias = true;

  programs.localsend.enable = true;

  documentation.dev.enable = true;

  programs.nix-ld.enable = true;
  services.envfs.enable = true;

  programs.i3lock.enable = true;

  programs.obs-studio = {
    enable = true;

    package = (
      pkgs.obs-studio.override {
        cudaSupport = true;
      }
    );

    plugins = with pkgs.obs-studio-plugins; [
      input-overlay
      obs-backgroundremoval
      obs-pipewire-audio-capture
      obs-vaapi
    ];
  };

  services.emacs.package = pkgs.myEmacs;

  services.gnome.gnome-keyring.enable = true;

  # List services that you want to enable:

  # Enable the OpenSSH daemon.
  services.openssh.enable = true;
  services.openssh.settings.X11Forwarding = true;
  services.openssh.settings.Macs = [
    # Defaults
    "hmac-sha2-512-etm@openssh.com"
    "hmac-sha2-256-etm@openssh.com"
    "umac-128-etm@openssh.com"

    # pass mobile app requires this
    "hmac-sha2-512"
  ];

  services.tailscale.enable = true;

  services.rex.loginServer = {
    enable = true;
    accounts.keegan.principals = [ "tailscale:keegan.csmith@gmail.com" ];
    # IPv6 is disabled on this host, so bind only its Tailscale IPv4 address.
    extraListen = [ "tailnet://100.68.47.17:7297" ];
  };

  services.avahi = {
    enable = true;
    nssmdns4 = true;
    settings.publish = {
      publish-addresses = true;
      publish-domain = true;
      disable-publishing = false;
      disable-user-service-publishing = false;
    };
  };

  services.pipewire = {
    # Allow audio streams to discovered AirPlay receivers.
    raopOpenFirewall = true;
    extraConfig.pipewire."10-airplay"."context.modules" = [
      { name = "libpipewire-module-raop-discover"; }
    ];
  };

  # pipewire uses this for realtime processing of audio.
  security.rtkit.enable = true;

  services.keybase.enable = true;

  # still using the plex user, need to migrate data first
  users.users.plex = {
    group = "plex";
    uid = 193;
  };
  users.groups.plex = {
    gid = 193;
  };

  # Keep library scans from seeing an empty media directory if the HDD fails to mount.
  systemd.services.jellyfin.unitConfig.RequiresMountsFor = [ "/var/lib/plex" ];
  services.jellyfin = {
    enable = true;
    openFirewall = true;
    user = "plex";
    group = "plex";
    dataDir = "/var/lib/jellyfin";
    cacheDir = "/var/cache/jellyfin";
  };

  services.kolide-launcher.enable = true;

  #  Track which specialisation I have activated, shown in i3status
  system.nixos.tags = [ "work" ];
  environment.etc."nix/profile-name".text = builtins.concatStringsSep "-" config.system.nixos.tags;
  specialisation.personal.configuration = {
    system.nixos.tags = lib.mkForce [ "personal" ];

    networking.nameservers = lib.mkForce [ "192.168.0.1" "8.8.8.8" ];

    services.kolide-launcher.enable = lib.mkForce false;

    security.sudo.wheelNeedsPassword = false;

    programs.steam.enable = true;
    programs.steam.gamescopeSession.enable = true;
    programs.gamemode.enable = true;

    environment.systemPackages = with pkgs; [ mangohud protonup-qt lutris bottles heroic prismlauncher ];

    services.transmission = {
      enable = true;
      package = pkgs.transmission_4;
      openFirewall = true;
      openRPCPort = true;
      user = "plex";
      group = "plex";
      home = "/var/lib/plex/transmission";
      settings = {
        rpc-bind-address = "0.0.0.0";
        rpc-whitelist = "127.0.0.1,100.*.*.*";
        rpc-host-whitelist = "habitat,habitat.local";
      };
    };
    systemd.services.sonarr.unitConfig.RequiresMountsFor = [ "/var/lib/plex" ];
    services.sonarr = {
      enable = true;
      openFirewall = true;
      user = "plex";
      group = "plex";
      dataDir = "/var/lib/sonarr";
    };
    systemd.services.radarr.unitConfig.RequiresMountsFor = [ "/var/lib/plex" ];
    services.radarr = {
      enable = true;
      openFirewall = true;
      user = "plex";
      group = "plex";
      dataDir = "/var/lib/radarr";
    };
    services.jackett = {
      enable = true;
      openFirewall = true;
      user = "plex";
      group = "plex";
      dataDir = "/var/lib/jackett";
    };
  };

  # Run TRIM for my SSD
  services.fstrim.enable = true;

  security.sudo = {
    enable = true;
  };

  # Default is performance. This seems like a more reasonable default, even
  # though this is a desktop machine.
  powerManagement.cpuFreqGovernor = "schedutil";

  nix.settings.allowed-users = [ "@wheel" ];
  nix.settings.trusted-users = [ "@wheel" ];

  virtualisation.docker.enable = true;

  # https://emudhra.we-have-a-problem.com/
  security.pki.caCertificateBlacklist = [
    "Comodo AAA Services root"
  ];

  # trust caddy cert. caddy start; curl localhost:2019/pki/ca/local | jq -r .root_certificate
  # trust mitmproxy CA. mitmdump --set confdir=~/.mitmproxy; cat ~/.mitmproxy/mitmproxy-ca-cert.pem
  security.pki.certificates = [
    ''
      -----BEGIN CERTIFICATE-----
      MIIBpDCCAUmgAwIBAgIQNDgI6Wjr9aSc2wN6B2kRyTAKBggqhkjOPQQDAjAwMS4w
      LAYDVQQDEyVDYWRkeSBMb2NhbCBBdXRob3JpdHkgLSAyMDI0IEVDQyBSb290MB4X
      DTI0MDkyNTEyMjYwOFoXDTM0MDgwNDEyMjYwOFowMDEuMCwGA1UEAxMlQ2FkZHkg
      TG9jYWwgQXV0aG9yaXR5IC0gMjAyNCBFQ0MgUm9vdDBZMBMGByqGSM49AgEGCCqG
      SM49AwEHA0IABD8ajn622yi/qvA4puFdj7nvEL+nExqjL3DXLYU550wAue1uMAte
      APcSIOeNV1emVKLmiZSdsV/N10D+4X4laO2jRTBDMA4GA1UdDwEB/wQEAwIBBjAS
      BgNVHRMBAf8ECDAGAQH/AgEBMB0GA1UdDgQWBBTB0aLqw0Mz16ltIIZ3kUYeRp+I
      kzAKBggqhkjOPQQDAgNJADBGAiEAlxEfmuFTDxX0RQu7NnEui6aPCO/QHBFk4l/c
      iD6Db90CIQD4MbQdv9w2WSpTBxY65SiNhxOM+n5UC6bPtSxn+NS6nA==
      -----END CERTIFICATE-----
    ''
    ''
      -----BEGIN CERTIFICATE-----
      MIIDNTCCAh2gAwIBAgIUP8BZLgD9TsWTAA5paU3cQEArMAcwDQYJKoZIhvcNAQEL
      BQAwKDESMBAGA1UEAwwJbWl0bXByb3h5MRIwEAYDVQQKDAltaXRtcHJveHkwHhcN
      MjYwNTA2MDkzOTEwWhcNMzYwNTA1MDkzOTEwWjAoMRIwEAYDVQQDDAltaXRtcHJv
      eHkxEjAQBgNVBAoMCW1pdG1wcm94eTCCASIwDQYJKoZIhvcNAQEBBQADggEPADCC
      AQoCggEBANXgvYo9V9baTW2295etztCqRNSs4bjPdqW9ZU5Wvo72QwzbjK2GJUiL
      BGiAarjb7uXfD6CwWg4zEH6CSkSEBYpYTi92ShykbUP9Pyd4B7ZVYlisFJVFLRwY
      qCtgII/9FuqzXfaWolCXwfjGHJt8Hylhhu3pgYU+FWRpButYLBZZumO2LOIMRW8p
      J/rTIaeGqITlc+42h3UdH6FyTzqHm3nTHL/zFLTM9uBC1UrOGYcTRE/GTM29y3hM
      D2n5Tfs9539/XPbCb8K+Vje/p/vJZy9JfiNA3CbBtoxCtLZdMeyYLEcU/iGBeRWY
      zTUMouvHobUbOqqEw6ajJX2xHk6RXLcCAwEAAaNXMFUwDwYDVR0TAQH/BAUwAwEB
      /zATBgNVHSUEDDAKBggrBgEFBQcDATAOBgNVHQ8BAf8EBAMCAQYwHQYDVR0OBBYE
      FKrKqMWsz+6HjlvrQ+qcUNCUbrWfMA0GCSqGSIb3DQEBCwUAA4IBAQAwi2n+TMwa
      h/H8X8qJUiM0WszBGr++JZ6U0HfNHsfgD8VG/UYYhHRYEmOhHK8/dns/vMft6OD5
      L/SZ2CoGmQ2DI3hYfnksjt4PmdvWtU4kZLdaLNCamGCv/duT+zi7zdXExPsLgiLR
      rtorc4pvlGt3Izca5X6vVWbAWwLf1KJqHgjRQ9u8Rv3Hj2RqfxRAbGZXlmd95eWN
      +FLcXNDhFi1vS5Hgiy4kGwsYheZ9eC8AFqbziIXGy/akCyMUladbfElv1OIWgHM0
      izgo8WXWRYXCthXA08icpVkf9xW6EusCJ0d779E4QyXMTc+08Al1TZTczJ2/sJNT
      vSjlsLEoOT/9
      -----END CERTIFICATE-----
    ''
  ];

  # Testing default for 23.05
  services.nscd.enableNsncd = true;

  # This value determines the NixOS release from which the default
  # settings for stateful data, like file locations and database versions
  # on your system were taken. It‘s perfectly fine and recommended to leave
  # this value at the release version of the first install of this system.
  # Before changing this value read the documentation for this option
  # (e.g. man configuration.nix or on https://nixos.org/nixos/options.html).
  system.stateVersion = "21.05"; # Did you read the comment?

}
