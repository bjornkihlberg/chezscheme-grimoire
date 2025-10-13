{ pkgs ? import <nixpkgs> {} }:

pkgs.mkShell {
  packages = [
    pkgs.chez
  ];

  buildInputs = [
    pkgs.sdl3
  ];

  shellHook = ''
    export LD_LIBRARY_PATH=${pkgs.sdl3}/lib:$LD_LIBRARY_PATH
  '';
}
