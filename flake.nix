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
      devShells = forAllSystems (pkgs:
        let
          sbclWithPackages = pkgs.sbcl.withPackages (ps: [
            ps.check-it
            ps.parachute
            ps.cffi
            ps.alexandria
          ]);
          texliveOracle = pkgs.texliveSmall.withPackages (ps: [ ps.collection-fontutils ]);
          lualibsModules = pkgs.callPackage ./src/lualibs/modules.nix {
            src = pkgs.texlive.bin.luatex.src;
          };
          cLibPath = pkgs.lib.makeLibraryPath [
            pkgs.lua5_3
            pkgs.zlib
          ];
          cIncludePath = pkgs.lib.concatStringsSep ":" [
            "${pkgs.lua5_3}/include"
            "${pkgs.zlib.dev}/include"
          ];
          pkgConfigPath = pkgs.lib.concatStringsSep ":" [
            "${pkgs.lua5_3}/lib/pkgconfig"
            "${pkgs.zlib.dev}/lib/pkgconfig"
          ];
        in
        {
          default = pkgs.mkShell {
            name = "lisptex-dev";

            packages = [
              texliveOracle
              sbclWithPackages
              pkgs.lua5_3
              pkgs.zlib
              pkgs.zlib.dev
              pkgs.pkg-config
              pkgs.qpdf
              pkgs.poppler-utils
            ];

            LISPTEX_TEXLIVE_ROOT = "${texliveOracle}";
            LISPTEX_LUA_INCLUDE = "${pkgs.lua5_3}/include";
            LISPTEX_LUA_LIB = "${pkgs.lua5_3}/lib";
            LISPTEX_ZLIB_INCLUDE = "${pkgs.zlib.dev}/include";
            LISPTEX_ZLIB_LIB = "${pkgs.zlib}/lib";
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
