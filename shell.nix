{ pkgs ? import <nixpkgs> {} }:

pkgs.mkShell {
  packages = [
    pkgs.clojure
    pkgs.openjdk
    pkgs.alsa-lib
    pkgs.alsa-plugins
    pkgs.pipewire
    pkgs.pulseaudio
  ];

  shellHook = ''
    export JAVA_HOME=${pkgs.openjdk}
    export LD_LIBRARY_PATH=${pkgs.alsa-lib}/lib:${pkgs.alsa-plugins}/lib:${pkgs.pulseaudio}/lib:$LD_LIBRARY_PATH
  '';
}
