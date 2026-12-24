{ lib, stdenv, texlua, zlib, src }:

stdenv.mkDerivation {
  pname = "lisptex-lualibs-modules";
  version = "luatex-1.22.0";
  inherit src;

  unpackPhase = ''
    tar -xzf $src --strip-components=1 --wildcards \
      '*/libs/lua53/lua53-src/src' \
      '*/libs/pplib/pplib-src/src/util' \
      '*/libs/zziplib' \
      '*/build-aux' \
      '*/texk/web2c/luatexdir/luaffi' \
      '*/texk/web2c/luatexdir/luafilesystem/src' \
      '*/texk/web2c/luatexdir/luamd5' \
      '*/texk/web2c/luatexdir/luapeg' \
      '*/texk/web2c/luatexdir/luasocket/src' \
      '*/texk/web2c/luatexdir/luazip/src' \
      '*/texk/web2c/luatexdir/luazlib' \
      '*/texk/web2c/luatexdir/slnunicode'
  '';

  buildInputs = [ texlua zlib ];

  # gzclose frees the file even when it reports an error, so a kept handle is freed again by __gc;
  # gzread returns -1 on error, which lgzip adds to a buffer length.
  postPatch = ''
    substituteInPlace texk/web2c/luatexdir/luazlib/lgzip.c \
      --replace-fail 'int ok = (gzclose(f) == Z_OK);' \
        '*(gzFile*)lua_touserdata(L, 1) = NULL; int ok = (gzclose(f) == Z_OK);' \
      --replace-fail 'nr = gzread(f, p, rlen);' \
        '{ int got = gzread(f, p, rlen); nr = got < 0 ? 0 : got; }'
  '';

  # LuaTeX's own Lua defines (m4/kpse-lua53-flags.m4). -Bsymbolic keeps every reference to the
  # module's own copies of the Lua sources inside the module.
  buildPhase = ''
    (cd libs/zziplib && patchShebangs configure ../../build-aux && ./configure --with-system-zlib)
    zzip=libs/zziplib/zziplib-src
    lua=libs/lua53/lua53-src/src
    lt=texk/web2c/luatexdir
    util=libs/pplib/pplib-src/src/util
    $CC -shared -fPIC -O2 -w ${lib.optionalString (!stdenv.hostPlatform.isDarwin) "-Wl,-Bsymbolic"} -o lualibs.so \
      -DLUA_COMPAT_MODULE -DLUA_COMPAT_5_2 -DLUAI_HASHLIMIT=6 \
      -DLUA_USE_POSIX -DLUA_USE_DLOPEN -DHAVE_UNISTD_H \
      -DLUASOCKET_DEBUG -D_USE_MMAP -D_LARGEFILE64_SOURCE \
      -I$lua -I$util -Ilibs/zziplib/include -I$zzip -I$lt/luaffi -I$lt/luaffi/dynasm \
      $lua/{lauxlib,lbaselib,lbitlib,lmathlib,loadlib}.c \
      $lt/luapeg/lpeg.c $lt/luafilesystem/src/lfs.c \
      $lt/luamd5/{md5,md5lib}.c $util/utilsha.c \
      $lt/luazlib/{lzlib,lgzip}.c $lt/slnunicode/slnunico.c \
      $lt/luaffi/{call,ctype,ffi,parser}.c \
      $lt/luasocket/src/{auxiliar,buffer,compat,except,inet,io,lua_preload,luasocket,mime}.c \
      $lt/luasocket/src/{options,select,serial,socket,tcp,timeout,udp}.c \
      $lt/luazip/src/luazip.c $zzip/zzip/{dir,err,fetch,file,info,plugin,stat,write,zip}.c \
      -llua -lz -ldl -lm
  '';

  installPhase = ''
    install -Dm755 lualibs.so $out/lib/lisptex/lualibs.so
  '';
}
