#!/usr/bin/env bash
set -euo pipefail

echo "=== TeX Live oracle ==="
luatex --version | head -n 3
lualatex --version | head -n 3
kpsewhich --version | head -n 1
LUAOTFLOAD_PATH="$(kpsewhich luaotfload.lua)"
echo "luaotfload.lua: ${LUAOTFLOAD_PATH}"
test -f "${LUAOTFLOAD_PATH}"

echo "=== Lua 5.3 & zlib ==="
lua -v
pkg-config --modversion lua
pkg-config --cflags --libs lua
test -f "${LISPTEX_LUA_INCLUDE}/lua.h"
test -f "${LISPTEX_LUA_INCLUDE}/lauxlib.h"
test -f "${LISPTEX_LUA_INCLUDE}/lualib.h"
pkg-config --modversion zlib
pkg-config --cflags --libs zlib
test -f "${LISPTEX_ZLIB_INCLUDE}/zlib.h"

echo "=== PDF tools ==="
qpdf --version | head -n 1
pdftoppm -v 2>&1 | head -n 1

echo "=== SBCL & ASDF libraries ==="
sbcl --version
sbcl --noinform --non-interactive \
  --eval '(require :asdf)' \
  --eval '(dolist (sys (list :alexandria :cffi :parachute :check-it))
            (asdf:load-system sys)
            (format t "LOADED ~A (~A)~%"
                    sys
                    (or (asdf:component-version (asdf:find-system sys)) "unversioned")))' \
  --eval '(cffi:load-foreign-library "liblua.so.5.3")' \
  --eval '(cffi:load-foreign-library "libz.so.1")' \
  --eval '(let ((zver (cffi:foreign-funcall "zlibVersion" :string)))
            (format t "CFFI libz zlibVersion: ~A~%" zver))' \
  --eval '(let ((lstate (cffi:foreign-funcall "luaL_newstate" :pointer)))
            (assert (not (cffi:null-pointer-p lstate)))
            (let ((lver (cffi:mem-ref (cffi:foreign-funcall "lua_version" :pointer lstate :pointer) :double)))
              (format t "CFFI liblua lua_version: ~A~%" lver))
            (cffi:foreign-funcall "lua_close" :pointer lstate :void))'

echo "=== End-to-end oracle smoke (lualatex -> qpdf --check -> pdftoppm) ==="
TMPD="$(mktemp -d)"
trap 'rm -rf "$TMPD"' EXIT
cat > "${TMPD}/smoke.tex" <<'EOF'
\documentclass{article}
\usepackage{fontspec}
\begin{document}
Hello lisptex oracle.
\end{document}
EOF
(cd "${TMPD}" && TEXMFVAR="${TMPD}/texmf-var" lualatex --interaction=nonstopmode smoke.tex >/dev/null)
qpdf --check "${TMPD}/smoke.pdf" >/dev/null
pdftoppm -png -r 72 "${TMPD}/smoke.pdf" "${TMPD}/page"
test -s "${TMPD}/page-1.png"
echo "Smoke PDF validated with qpdf and rasterized to ${TMPD}/page-1.png ($(wc -c < "${TMPD}/page-1.png") bytes)."
echo "ALL CHECKS PASSED."
