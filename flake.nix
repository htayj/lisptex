{
  description = "lisptex: LuaLaTeX-parity TeX engine in Common Lisp";

  inputs = {
    nixpkgs.url = "github:NixOS/nixpkgs/3ec636362e1816bc2f0888fa0fa2c69f1bc9e504";
  };

  outputs = { self, nixpkgs }:
    let
      systems = [
        "x86_64-linux"
        "aarch64-linux"
        "x86_64-darwin"
        "aarch64-darwin"
      ];
      forAllSystems = f: nixpkgs.lib.genAttrs systems (system: f nixpkgs.legacyPackages.${system});
    in
    {
      # The l3build tests of the releases of LaTeX and L3 that the oracle has, and the few .lvt files
      # that TeX Live itself contains. Used by scripts/test/import-lvt.sh.
      packages = forAllSystems (pkgs: {
        lvt-tests = pkgs.linkFarm "lisptex-lvt-tests" {
          latex2e = pkgs.fetchFromGitHub {
            owner = "latex3";
            repo = "latex2e";
            tag = "release-2025-11-01";
            hash = "sha256-YQzQhlxpSCDPb7Nowh00Ym3xlT+xz0CE4mAfce9G4qw=";
          };
          latex3 = pkgs.fetchFromGitHub {
            owner = "latex3";
            repo = "latex3";
            tag = "2026-01-19";
            hash = "sha256-jO1qWBM4eYQhtTqofxtUpVDCWn5DMeYlcU4GAUFtKF0=";
          };
          multiexpand = pkgs.texlive.pkgs.multiexpand.texdoc;
          fontscripts = pkgs.texlive.pkgs.fontscripts.tex;
        };
      } // pkgs.lib.optionalAttrs (pkgs.stdenv.hostPlatform.system == "x86_64-linux") {
        mallet = pkgs.callPackage ./nix/mallet.nix { };
      });

      checks = forAllSystems (pkgs:
        pkgs.lib.optionalAttrs (pkgs.stdenv.hostPlatform.system == "x86_64-linux") {
          lint = pkgs.runCommand "lisptex-lint" {
            nativeBuildInputs = [ self.packages.${pkgs.stdenv.hostPlatform.system}.mallet ];
          } ''
            export HOME="$TMPDIR"
            bash ${self}/scripts/test/lint.sh
            touch "$out"
          '';
        });

      devShells = forAllSystems (pkgs:
        let
          sbclWithPackages = pkgs.sbcl.withPackages (ps: [
            ps.check-it
            ps.parachute
            ps.cffi
            ps.alexandria
          ]);
          # The Lua that LuaTeX embeds: TeX Live's copy of 5.3.6 with its patches (TLpatches), built
          # with m4/kpse-lua53-flags.m4's defines and the sources of libs/lua53/Makefile.am. lua.c goes into
          # its own `lua' binary instead of the library.
          texlua = pkgs.stdenv.mkDerivation {
            pname = "lisptex-texlua53";
            version = "5.3.6";
            src = pkgs.texlive.bin.luatex.src;
            unpackPhase = "tar -xzf $src --strip-components=1 --wildcards '*/libs/lua53/lua53-src/src'";
            buildPhase = ''
              cd libs/lua53/lua53-src/src
              $CC -shared -fPIC -O2 -o liblua.so.5.3 -Wl,-soname,liblua.so.5.3 \
                -DLUA_COMPAT_MODULE -DLUA_COMPAT_5_2 -DLUAI_HASHLIMIT=6 \
                -DLUA_USE_POSIX -DLUA_USE_DLOPEN -DHAVE_UNISTD_H \
                $(ls *.c | grep -Ev '^(lua|luac)\.c$') -ldl -lm
              $CC -O2 -o lua -DLUA_COMPAT_MODULE -DLUA_COMPAT_5_2 -DLUA_USE_POSIX lua.c \
                liblua.so.5.3 -Wl,-rpath,$out/lib
            '';
            installPhase = ''
              install -Dm755 liblua.so.5.3 $out/lib/liblua.so.5.3
              ln -s liblua.so.5.3 $out/lib/liblua.so
              install -Dm755 lua $out/bin/lua
              install -Dm644 -t $out/include lua.h luaconf.h lualib.h lauxlib.h lua.hpp
              mkdir -p $out/lib/pkgconfig
              printf '%s\n' "Name: Lua" "Description: LuaTeX's Lua" "Version: 5.3.6" \
                "Libs: -L$out/lib -llua" "Cflags: -I$out/include" > $out/lib/pkgconfig/lua.pc
            '';
          };
          texliveOracle = pkgs.texliveSmall.withPackages (ps: [
            ps.collection-fontutils
            ps.l3build
            ps.lualatex-math
            ps.tex-gyre
            ps.tex-gyre-math

            ps.biblatex
            ps.biber
            ps.logreq
            ps.xstring
            ps.siunitx
            ps.translations
            ps.enumitem
            ps.pgfplots
            ps.tcolorbox
            ps.environ
            ps.trimspaces
            ps.pdfcol
            ps.tikzfill
            ps.verbatimbox
            ps.listingsutf8
            ps.cleveref
            ps.luacode
            ps.luamplib
            ps.piton
            ps.marginalia
            ps.transparent
            ps.chemfig
            ps.simplekv
            ps.algorithm2e
            ps.ifoddpage
            ps.relsize
            ps.algorithmicx
            ps.algorithms
            ps.todonotes
            ps.tabularray
            ps.ninecolors
            ps.varwidth
            ps.circuitikz
            ps.csquotes
            ps.glossaries
            ps.glossaries-english
            ps.mfirstuc
            ps.tracklang
            ps.datatool
            ps.xfor
            ps.fp
            ps.substr
            ps.supertabular
            ps.imakeidx
            ps.standalone
            ps.adjustbox
            ps.collectbox
            ps.currfile
            ps.filemod
            ps.gincltex
            ps.luatex85
            ps.preview
            ps.svn-prov
            ps.wrapfig
            ps.titlesec
            ps.mhchem
            ps.chemgreek
            ps.tikz-cd
            ps.forest
            ps.elocalloc
            ps.inlinedef
            ps.pgfopts
            ps.fandol
            ps.luatexja
            ps.haranoaji
            ps.jlreq
            ps.jsclasses
            ps.bxjscls
            ps.ctex
            ps.pxrubrica
            ps.ptex-fonts
            ps.adobemapping
            ps.biblatex-apa
            ps.chinese-jfm
            ps.type1cm
            ps.bibtex8
          ]);
          # The trees TeX Live's formats were built against, by package: nixpkgs dumps a format with
          # only the packages it depends on, and what INITEX finds decides what the format holds.
          formatTrees = pkgs.lib.concatMapStringsSep ":" (env: "${env.__formatsOf}=${env.texmfdist}")
            (builtins.filter (path: (path.__formatsOf or null) != null) texliveOracle.paths);
          lualibsModules = pkgs.callPackage ./src/lualibs/modules.nix {
            src = pkgs.texlive.bin.luatex.src;
            inherit texlua;
          };
          # Arabic, Nastaliq and Devanagari and colour fonts that come with LuaTeX's luaharfbuzz.
          testFonts = pkgs.runCommand "lisptex-test-fonts" { } ''
            mkdir $out
            tar -xzf ${pkgs.texlive.bin.luatex.src} -C $out --strip-components=6 \
              --wildcards '*/texk/web2c/luatexdir/luaharfbuzz/fonts/*.ttf'
          '';
          # Variable fonts: glyf outlines with gvar, and CFF2 outlines.
          variableFonts = pkgs.runCommand "lisptex-variable-fonts" { } ''
            mkdir $out
            for package in ${pkgs.inter} ${pkgs.roboto-flex} ${pkgs.source-serif} ${pkgs.source-han-sans-vf-otf}; do
              find -L "$package" -type f \( -iname '*variable*' -o -iname '*flex*' -o -iname '*-vf*' -o -iname '*\[*' \) \
                \( -name '*.ttf' -o -name '*.otf' -o -name '*.ttc' \) -exec cp -n {} $out/ \;
            done
            test -n "$(ls $out)"
          '';
          cLibPath = pkgs.lib.makeLibraryPath [
            texlua
            pkgs.zlib
          ];
          cIncludePath = pkgs.lib.concatStringsSep ":" [
            "${texlua}/include"
            "${pkgs.zlib.dev}/include"
          ];
          pkgConfigPath = pkgs.lib.concatStringsSep ":" [
            "${texlua}/lib/pkgconfig"
            "${pkgs.zlib.dev}/lib/pkgconfig"
          ];
        in
        {
          default = pkgs.mkShell {
            name = "lisptex-dev";

            packages = [
              texliveOracle
              sbclWithPackages
              texlua
              pkgs.zlib
              pkgs.zlib.dev
              pkgs.pkg-config
              pkgs.qpdf
              pkgs.poppler-utils
            ] ++ pkgs.lib.optionals (pkgs.stdenv.hostPlatform.system == "x86_64-linux") [
              self.packages.${pkgs.stdenv.hostPlatform.system}.mallet
            ];

            LISPTEX_TEXLIVE_ROOT = "${texliveOracle}";
            LISPTEX_FORMAT_TREES = formatTrees;
            # The clock of the builds that dumped those formats: a format keeps what it read of it.
            LISPTEX_FORMAT_EPOCH = "315532800";
            LISPTEX_LUA_INCLUDE = "${texlua}/include";
            LISPTEX_LUA_LIB = "${texlua}/lib";
            LISPTEX_ZLIB_INCLUDE = "${pkgs.zlib.dev}/include";
            LISPTEX_ZLIB_LIB = "${pkgs.zlib}/lib";
            LISPTEX_TEST_FONTS = "${testFonts}";
            LISPTEX_VARIABLE_FONTS = "${variableFonts}";
            LISPTEX_LUALIBS = "${lualibsModules}/lib/lisptex/lualibs.so";

            shellHook = ''
              _cl_sr="''${CL_SOURCE_REGISTRY:-}"
              _cl_sr="''${_cl_sr%:}"
              export CL_SOURCE_REGISTRY="$PWD''${_cl_sr:+:$_cl_sr}"
              unset _cl_sr
              export LD_LIBRARY_PATH="${cLibPath}''${LD_LIBRARY_PATH:+:$LD_LIBRARY_PATH}"
              export C_INCLUDE_PATH="${cIncludePath}''${C_INCLUDE_PATH:+:$C_INCLUDE_PATH}"
              export PKG_CONFIG_PATH="${pkgConfigPath}''${PKG_CONFIG_PATH:+:$PKG_CONFIG_PATH}"
            '';
          };
        });
    };
}
