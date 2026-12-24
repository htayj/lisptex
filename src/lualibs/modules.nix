{ lib, stdenv, texlua, zlib, harfbuzzFull, src }:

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
      '*/texk/web2c/cwebdir' \
      '*/texk/web2c/mplibdir' \
      '*/texk/web2c/luatexdir/lua/mplibstuff.c' \
      '*/texk/web2c/luatexdir/lua/texluac.c' \
      '*/texk/web2c/luatexdir/luaffi' \
      '*/texk/web2c/luatexdir/luaharfbuzz/src/luaharfbuzz' \
      '*/texk/web2c/luatexdir/luafilesystem/src' \
      '*/texk/web2c/luatexdir/luamd5' \
      '*/texk/web2c/luatexdir/luapeg' \
      '*/texk/web2c/luatexdir/luasocket/src' \
      '*/texk/web2c/luatexdir/luazip/src' \
      '*/texk/web2c/luatexdir/luazlib' \
      '*/texk/web2c/luatexdir/slnunicode'
  '';

  buildInputs = [ texlua zlib harfbuzzFull ];

  # gzclose frees the file even when it reports an error, so a kept handle is freed again by __gc;
  # gzread returns -1 on error, which lgzip adds to a buffer length. psout.w reads the font map for
  # the first instance of MetaPost only, and a later one that needs it recurses without end.
  postPatch = ''
    substituteInPlace texk/web2c/luatexdir/luazlib/lgzip.c \
      --replace-fail 'int ok = (gzclose(f) == Z_OK);' \
        '*(gzFile*)lua_touserdata(L, 1) = NULL; int ok = (gzclose(f) == Z_OK);' \
      --replace-fail 'nr = gzread(f, p, rlen);' \
        '{ int got = gzread(f, p, rlen); nr = got < 0 ? 0 : got; }'
    substituteInPlace texk/web2c/mplibdir/psout.w \
      --replace-fail 'if (isread == 0) {' \
        'if (isread == 0 || (mp->ps->tfm_tree == NULL && mp->last_ps_fnum < mp->last_fnum)) {'
  '';

  # mp.w exceeds the table sizes of the plain ctangle, so they get the values of TeX Live's change
  # files (comm-w2c.h, ctang-w2c.ch). mpmathbinary, the svg and the png backends stay out:
  # LuaTeX links the stubs of mplibstuff.c. mp.w wants png.h for a version number it never prints.
  preBuild = ''
    mp=texk/web2c/mplibdir
    mkdir -p mplib/w2c
    sed -i -E 's/^#define (max_bytes|max_toks) [0-9]+/#define \1 1000000/
               s/^#define (max_names|max_texts) [0-9]+/#define \1 10239/
               s/^#define max_sections [0-9]+/#define max_sections 4000/
               s/^#define buf_size 200/#define buf_size 1000/
               s/^#define hash_size 353/#define hash_size 8501/' texk/web2c/cwebdir/{common,ctangle}.c
    $CC -O1 -w -o mplib/ctangle texk/web2c/cwebdir/{ctangle,common}.c
    for web in mp mpmath mpmathbinary mpmathdecimal mpmathdouble mpmathinterval mpstrings psout \
               pngout svgout tfmin; do
      (cd mplib && cp ../$mp/$web.w . && ./ctangle $web.w - $web.c)
      test -s mplib/$web.c
    done
    printf '%s\n' '#define HAVE_UNISTD_H 1' '#define HAVE_LABS 1' \
      '#include <assert.h>' '#include <errno.h>' '#include <float.h>' '#include <limits.h>' '#include <string.h>' \
      '#define FATAL1(text, x) (fprintf(stderr, "luatex: fatal: " text ".\n", x), exit(1))' \
      'static inline char *xstrdup(const char *s) { return strdup(s); }' > mplib/w2c/config.h
    printf '%s\n' '#define PNG_LIBPNG_VER_STRING ""' 'extern char png_libpng_ver[];' > mplib/png.h
  '';

  # LuaTeX's own Lua defines (m4/kpse-lua53-flags.m4). -Bsymbolic keeps every reference to the
  # module's own copies of the Lua sources inside the module.
  buildPhase = ''
    runHook preBuild
    (cd libs/zziplib && patchShebangs configure ../../build-aux && ./configure --with-system-zlib)
    zzip=libs/zziplib/zziplib-src
    lua=libs/lua53/lua53-src/src
    lt=texk/web2c/luatexdir
    util=libs/pplib/pplib-src/src/util
    $CC -shared -fPIC -O2 -w ${lib.optionalString (!stdenv.hostPlatform.isDarwin) "-Wl,-Bsymbolic,-z,defs"} -o lualibs.so \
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
      -Implib -I$mp -I${harfbuzzFull.dev}/include/harfbuzz \
      $mp/{lmplib,avl,decContext,decNumber}.c $lt/lua/mplibstuff.c ${./texhost.c} \
      mplib/{mp,mpmath,mpmathdecimal,mpmathdouble,mpstrings,psout,tfmin}.c \
      $lt/luaharfbuzz/src/luaharfbuzz/*.c \
      -llua -lz -lharfbuzz -ldl -lm
    # texluac needs the inner functions of Lua, so it gets a Lua of its own.
    mkdir -p luac/lua
    printf '%s\n' '#include "lua.h"' '#include "lualib.h"' 'int luac_main(int ac, char *av[]);' > luac/lua/luatex-api.h
    $CC -shared -fPIC -O2 -w ${lib.optionalString (!stdenv.hostPlatform.isDarwin) "-Wl,-Bsymbolic"} -o luac.so \
      -DLUA_COMPAT_MODULE -DLUA_COMPAT_5_2 -DLUAI_HASHLIMIT=6 \
      -DLUA_USE_POSIX -DLUA_USE_DLOPEN -DHAVE_UNISTD_H \
      -Iluac -I$lua $lt/lua/texluac.c $(ls $lua/*.c | grep -Ev '/(lua|luac)\.c$') -ldl -lm
  '';

  installPhase = ''
    install -Dm755 -t $out/lib/lisptex lualibs.so luac.so
  '';
}
