{ lib, stdenv, lua5_3, zlib, src }:

stdenv.mkDerivation {
  pname = "lisptex-lualibs-modules";
  version = "luatex-1.22.0";
  inherit src;

  unpackPhase = ''
    tar -xzf $src --strip-components=1 --wildcards \
      '*/libs/lua53/lua53-src/src' \
      '*/libs/pplib/pplib-src/src/util' \
      '*/texk/web2c/luatexdir/luafilesystem/src' \
      '*/texk/web2c/luatexdir/luamd5' \
      '*/texk/web2c/luatexdir/luapeg' \
      '*/texk/web2c/luatexdir/luazlib' \
      '*/texk/web2c/luatexdir/slnunicode'
  '';

  buildInputs = [ lua5_3 zlib ];

  # LuaTeX's own Lua defines (m4/kpse-lua53-flags.m4). lauxlib.c supplies luaL_openlib, which
  # nixpkgs' liblua leaves out; -Bsymbolic keeps every reference to these copies inside the module.
  buildPhase = ''
    lua=libs/lua53/lua53-src/src
    lt=texk/web2c/luatexdir
    util=libs/pplib/pplib-src/src/util
    $CC -shared -fPIC -O2 -w ${lib.optionalString (!stdenv.hostPlatform.isDarwin) "-Wl,-Bsymbolic"} -o lualibs.so \
      -DLUA_COMPAT_MODULE -DLUA_COMPAT_5_2 -DLUAI_HASHLIMIT=6 \
      -DLUA_USE_POSIX -DLUA_USE_DLOPEN -DHAVE_UNISTD_H \
      -I$lua -I$util \
      $lua/{lauxlib,lbaselib,lbitlib,lmathlib,loadlib}.c \
      $lt/luapeg/lpeg.c $lt/luafilesystem/src/lfs.c \
      $lt/luamd5/{md5,md5lib}.c $util/utilsha.c \
      $lt/luazlib/{lzlib,lgzip}.c $lt/slnunicode/slnunico.c \
      -llua -lz -ldl -lm
  '';

  installPhase = ''
    install -Dm755 lualibs.so $out/lib/lisptex/lualibs.so
  '';
}
