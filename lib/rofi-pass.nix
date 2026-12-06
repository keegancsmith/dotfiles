{ lib, stdenv, fetchFromGitHub, makeBinaryWrapper, coreutils, findutils, gawk, gnugrep, gnused, libnotify, pwgen, rofi, util-linuxMinimal, pass, xclip, xdotool }:

stdenv.mkDerivation {
  pname = "rofi-pass";
  version = "2.0.2-unstable-2024-06-16";

  src = fetchFromGitHub {
    owner = "carnager";
    repo = "rofi-pass";
    rev = "37c4c862deb133a85b7d72989acfdbd2ef16b8ad";
    hash = "sha256-1lPNj47vTPLBK7mVm+PngV8C/ZsjJ2EN4ffXGU2TlQo=";
  };

  nativeBuildInputs = [ makeBinaryWrapper ];
  dontBuild = true;

  installPhase = ''
    runHook preInstall
    install -Dm755 rofi-pass $out/bin/rofi-pass
    install -Dm644 config.example $out/share/doc/rofi-pass/config.example
    runHook postInstall
  '';

  wrapperPath = lib.makeBinPath [
    coreutils
    findutils
    gawk
    gnugrep
    gnused
    libnotify
    pwgen
    rofi
    util-linuxMinimal
    (pass.withExtensions (ext: [ ext.pass-otp ]))
    xclip
    xdotool
  ];

  fixupPhase = ''
    runHook preFixup
    patchShebangs $out/bin
    wrapProgram $out/bin/rofi-pass \
      --prefix PATH : "$wrapperPath" \
      --set-default ROFI_PASS_BACKEND xdotool \
      --set-default ROFI_PASS_CLIPBOARD_BACKEND xclip
    runHook postFixup
  '';

  meta = {
    description = "Script to make rofi work with password-store";
    mainProgram = "rofi-pass";
    homepage = "https://github.com/carnager/rofi-pass";
    license = lib.licenses.gpl3;
    platforms = lib.platforms.linux;
  };
}
