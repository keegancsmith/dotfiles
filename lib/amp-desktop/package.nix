{ lib
, stdenv
, fetchurl
, dpkg
, autoPatchelfHook
, makeWrapper
, wrapGAppsHook3
, alsa-lib
, at-spi2-atk
, at-spi2-core
, cairo
, cups
, dbus
, expat
, glib
, gtk3
, libdrm
, libGL
, libgbm
, libnotify
, libsecret
, libuuid
, libx11
, libxcb
, libxcomposite
, libxdamage
, libxext
, libxfixes
, libxkbcommon
, libxrandr
, libxscrnsaver
, libxtst
, nspr
, nss
, pango
, systemdLibs
, xdg-utils
}:

stdenv.mkDerivation rec {
  pname = "amp-desktop";
  # Bumped by ./update.sh from Amp's apt repository.
  version = "0.1.29927281";

  src = fetchurl {
    url = "https://static.ampcode.com/linux/${version}/amp-desktop-${version}-amd64.deb";
    hash = "sha256-inNuQ90hCnvjyKQAvNInRcMIbcXNmuY+PiqQmc1tJ48=";
  };

  nativeBuildInputs = [ dpkg autoPatchelfHook makeWrapper wrapGAppsHook3 ];

  buildInputs = [
    alsa-lib
    at-spi2-atk
    at-spi2-core
    cairo
    cups
    dbus
    expat
    glib
    gtk3
    libdrm
    libgbm
    libx11
    libxcb
    libxcomposite
    libxdamage
    libxext
    libxfixes
    libxkbcommon
    libxrandr
    nspr
    nss
    pango
    stdenv.cc.cc.lib
    systemdLibs
  ];

  # Chromium dlopen()s these rather than linking them.
  runtimeDependencies = [
    libGL
    libnotify
    libsecret
    (lib.getLib libuuid)
    libxscrnsaver
    libxtst
    (lib.getLib systemdLibs)
  ];

  dontBuild = true;
  dontWrapGApps = true;

  unpackPhase = ''
    runHook preUnpack
    # chrome-sandbox is setuid in the deb, which dpkg -x refuses to extract.
    dpkg --fsys-tarfile $src | tar --extract --no-same-permissions
    runHook postUnpack
  '';

  installPhase = ''
    runHook preInstall

    mkdir -p $out/bin $out/share
    cp -r opt/amp $out/amp
    cp -r usr/share/{applications,icons} $out/share/

    # Unprivileged user namespaces work on NixOS, so Electron's namespace
    # sandbox is used and the setuid helper is not needed.
    rm $out/amp/chrome-sandbox

    substituteInPlace $out/share/applications/amp-desktop.desktop \
      --replace-fail /opt/amp/amp-desktop $out/bin/amp-desktop

    runHook postInstall
  '';

  postFixup = ''
    makeWrapper $out/amp/amp-desktop $out/bin/amp-desktop \
      "''${gappsWrapperArgs[@]}" \
      --suffix PATH : ${lib.makeBinPath [ xdg-utils ]}
  '';

  passthru.updateScript = ./update.sh;

  meta = {
    description = "Desktop app for Amp, the frontier coding agent";
    homepage = "https://ampcode.com/docs/apps/linux";
    license = lib.licenses.unfree;
    mainProgram = "amp-desktop";
    platforms = [ "x86_64-linux" ];
    sourceProvenance = [ lib.sourceTypes.binaryNativeCode ];
  };
}
