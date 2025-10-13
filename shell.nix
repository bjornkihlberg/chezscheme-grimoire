{ pkgs ? import <nixpkgs> {} }:

pkgs.mkShell {
  packages = [
    pkgs.chez
  ];

  buildInputs = [
    pkgs.sdl3
  ];
}
