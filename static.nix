# Taşınabilir atsfmt paketi (Linux; x86_64'te denendi). Hedef makinede Nix, GHC
# ya da ATS2 gerekmez.
#
#   nix-build static.nix     # sonuç: result/atsfmt-<sürüm>-<sistem>.tar.gz
#
# Paketin içi:
#   bin/atsfmt          başlatıcı: yanındaki patsopt ve prelude ile çalıştırır
#   libexec/atsfmt      statik
#   libexec/patsopt     statik (sözdizimi denetimi)
#   share/ats2/prelude  patsopt çözümleme için de bunları okur
#
{ pkgs ? import <nixpkgs> {} }:

let
  inherit (pkgs) lib;
  hl = pkgs.haskell.lib.compose;

  src = lib.fileset.toSource {
    root = ./.;
    fileset = lib.fileset.unions [
      ./ats-format.cabal
      ./LICENSE
      ./README.md
      ./app
      ./src
      ./test
      ./man
      ./examples
    ];
  };

  # GHC'nin çalışma zamanının istediği C kütüphanelerinin .a dosyaları
  withStaticLib = p: p.overrideAttrs (_: { dontDisableStatic = true; });
  libDirs = [
    "${pkgs.glibc.static}/lib"
    "${lib.getLib (pkgs.gmp.override { withStatic = true; })}/lib"
    "${lib.getLib (withStaticLib pkgs.libffi)}/lib"
    "${lib.getLib (withStaticLib pkgs.numactl)}/lib"
    "${lib.getLib pkgs.elfutils}/lib"
    "${pkgs.zlib.static}/lib"
    "${(pkgs.bzip2.override { enableStatic = true; }).out}/lib"
    "${(pkgs.xz.override { enableStatic = true; }).out}/lib"
    "${(pkgs.zstd.override { static = true; }).out}/lib"
  ];
  # libdw.a ve libelf.a'nın bağımlılıkları; GHC bunları kendisi eklemez
  trailing = [ "elf" "z" "bz2" "lzma" "zstd" ];

  atsfmt = lib.pipe (pkgs.haskellPackages.callCabal2nix "ats-format" src { }) [
    # testler normal derlemede çalışır; burada yalnız taşınabilir dosya üretilir
    hl.dontCheck
    hl.dontHaddock
    hl.justStaticExecutables
    # -static paylaşımlı kütüphane bağlanırken kullanılamaz
    hl.disableSharedLibraries
    hl.disableSharedExecutables
    (hl.appendConfigureFlags
      ([ "--ghc-option=-optl=-static" ]
        ++ map (d: "--extra-lib-dirs=${d}") libDirs
        ++ map (l: "--ghc-option=-optl=-l${l}") trailing))
  ];

  # musl ile statik; atsfmt onu yalnız sözdizimi denetimi için çağırır
  # Makefile'ları hedef öneki olmadan "ld", "ar" ve "ranlib" çağırıyor
  ats2 = pkgs.pkgsStatic.ats2.overrideAttrs (old: {
    preBuild = (old.preBuild or "") + ''
      mkdir -p "$TMPDIR/shim"
      ln -s "$(command -v "$LD")" "$TMPDIR/shim/ld"
      ln -s "$(command -v "$AR")" "$TMPDIR/shim/ar"
      ln -s "$(command -v "$RANLIB")" "$TMPDIR/shim/ranlib"
      export PATH="$TMPDIR/shim:$PATH"
    '';
  });

  launcher = pkgs.writeText "atsfmt-launcher" ''
    #!/bin/sh
    root=$(dirname -- "$(dirname -- "$(readlink -f -- "$0")")")
    PATSHOME=$root/share/ats2
    PATH=$root/libexec:$PATH
    export PATSHOME PATH
    exec "$root/libexec/atsfmt" "$@"
  '';

  name = "atsfmt-${atsfmt.version}-${pkgs.stdenv.hostPlatform.system}";
in
pkgs.runCommandCC "atsfmt-static-${atsfmt.version}" { } ''
  home=$(echo ${ats2}/lib/ats2-postiats-*)
  mkdir -p ${name}/bin ${name}/libexec ${name}/share/ats2 $out
  install -m755 ${launcher} ${name}/bin/atsfmt
  install -m755 ${atsfmt}/bin/atsfmt ${name}/libexec/atsfmt
  install -m755 "$(find -L ${ats2} -type f -name patsopt -perm -u+x | head -n 1)" ${name}/libexec/patsopt
  $STRIP ${name}/libexec/*
  cp -r "$home/prelude" ${name}/share/ats2/
  cp ${./LICENSE} ${name}/LICENSE
  # patsopt ve prelude GPL-3.0-or-later
  tar -xzf ${ats2.src} --wildcards -O '*/COPYING' > ${name}/LICENSE.ats2
  chmod -R u+w ${name}
  tar --sort=name --owner=0 --group=0 --numeric-owner --mtime=@1 \
      -czf $out/${name}.tar.gz ${name}
''
