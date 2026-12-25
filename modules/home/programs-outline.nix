{ pkgs, outlineEditor, ... }:
{
  home.packages = [ outlineEditor.packages.${pkgs.stdenv.hostPlatform.system}.default ];
}
