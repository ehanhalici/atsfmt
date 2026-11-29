{ pkgs ? import <nixpkgs> {} }:

let
  # Bağımlılıklar nixpkgs'den gelir; Hackage indeksi gerekmez.
  ghc = pkgs.haskellPackages.ghcWithPackages (p: with p; [
    # atsfmt
    containers
    directory
    filepath
    process
    text
    toml-parser
    # testler
    hspec
  ]);
in
pkgs.mkShell {
  name = "ats-format-env";

  nativeBuildInputs = with pkgs; [
    ghc
    cabal-install

    git         # dizin taramasında .gitignore (git check-ignore)
    clang-tools # clang-format = true ayarı

    ats2        # atsfmt sözdizimini patsopt'a denetletir (çalışırken de gerekir)
    python3     # test/check-corpus.py, test/check-cli.py
  ];

  shellHook = ''
    # patsopt'un prelude'u bulabilmesi için
    export PATSHOME=$(ls -d ${pkgs.ats2}/lib/ats2-postiats-* ${pkgs.ats2}/share/ats2-postiats-* 2>/dev/null | head -n 1)
    export PATSHOMERELOC=$PATSHOME

    echo "ats-format ortamı hazır (ghc, cabal, ats2)."
  '';
}
