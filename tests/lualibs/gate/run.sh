#!/usr/bin/env bash
# Compare what luaotfload's font reader and lualibs do under texlua and `lisptex --luaonly'.
# Run inside `nix develop' after `make build'. Arguments: fonts, instead of the default ones.
set -uo pipefail

here="$(cd "$(dirname "${BASH_SOURCE[0]}")" && pwd)"
lisptex="${LISPTEX:-$here/../../../build/lisptex}"
out="$(mktemp -d "${TMPDIR:-/tmp}/lualibs-gate-XXXXXX")"
nixpkgs="github:NixOS/nixpkgs/$(jq -r .nodes.nixpkgs.locked.rev "$here/../../../flake.lock")"
ulimit -v "${GATE_KILOBYTES:-12000000}"

package() { nix build --no-link --print-out-paths "$nixpkgs#$1"; }

if [ "$#" -gt 0 ]; then
  fonts=("$@")
else
  lm="$(dirname "$(kpsewhich lmroman10-regular.otf)")"
  public="$(dirname "$lm")"
  gyre="$(package texlivePackages.tex-gyre.tex)/fonts/opentype/public/tex-gyre"
  gyremath="$(package texlivePackages.tex-gyre-math.tex)/fonts/opentype/public/tex-gyre-math"
  libertinus="$(package texlivePackages.libertinus-fonts.tex)/fonts/opentype/public/libertinus-fonts"
  stix="$(package texlivePackages.stix2-otf.tex)/fonts/opentype/public/stix2-otf"
  haranoaji="$(package texlivePackages.haranoaji.tex)/fonts/opentype/public/haranoaji"
  inter="$(package inter)/share/fonts/truetype"
  fonts=(
    "$lm"/{lmroman10-regular,lmroman10-italic,lmsans10-bold,lmmono10-regular,lmromancaps10-regular}.otf
    "$public"/lm-math/*.otf "$public"/philokalia/*.otf
    "$public"/../../truetype/public/mpchess/*.ttf
    "$gyre"/{texgyretermes-regular,texgyrepagella-italic,texgyreheros-bold,texgyrecursor-regular,texgyrechorus-mediumitalic}.otf
    "$gyremath"/{texgyretermes,texgyredejavu}-math.otf
    "$libertinus"/{LibertinusSerif-Regular,LibertinusSerif-Italic,LibertinusSans-Bold,LibertinusMath-Regular,LibertinusKeyboard-Regular}.otf
    "$stix"/{STIXTwoMath-Regular,STIXTwoText-Regular}.otf
    "$haranoaji"/HaranoAjiMincho-Regular.otf
    "$inter"/InterVariable.ttf "$inter/InterVariable.ttf::weight=650" "$inter"/Inter.ttc
  )
fi

both() {
  local reference="$1" subject="$2" script="$3"
  shift 3
  mkdir -p "$reference" "$subject"
  timeout 300 texlua "$here/$script" "$reference" "$@" >"$reference.log" 2>&1 &
  timeout 300 "$lisptex" --luaonly "$here/$script" "$subject" "$@" >"$subject.log" 2>&1
  local mine=$?
  wait $!
  local theirs=$?
  [ "$mine" = 0 ] && [ "$theirs" = 0 ] && return
  echo "exit codes: texlua $theirs, lisptex $mine; see $reference.log and $subject.log"
  return 1
}

failed=0
check() {
  local name="$1" a="$2" b="$3" verdict=identical
  if ! diff -r "$a" "$b" >/dev/null; then verdict=DIFFERENT; failed=1; fi
  printf '%-10s %10s bytes  %s\n' "$verdict" "$(du -sbL "$a" | cut -f1)" "$name"
}

# The reader keeps the features of a lookup in the order in which Lua's `next' yields the scripts
# (font-dsp.lua, reorderfeatures). That depends on the hash seed of the process, so two runs of
# texlua can differ. A dump has to equal that of one of at most eight runs in every octet.
for i in "${!fonts[@]}"; do
  both "$out/a$i" "$out/b$i" fonts.lua "${fonts[$i]}" || failed=1
  runs=1
  while [ "$runs" -lt 8 ] && ! diff -r "$out/a$i" "$out/b$i" >/dev/null; do
    runs=$((runs + 1))
    timeout 300 texlua "$here/fonts.lua" "$out/a$i" "${fonts[$i]}" >"$out/a$i.log" 2>&1
  done
  check "$(basename "${fonts[$i]}")$([ "$runs" = 1 ] || echo " (texlua run $runs)")" "$out/a$i" "$out/b$i"
done

# Every run has another hash seed. All of them, of both engines, have to give the same names.
for mode in merged separate; do
  mkdir -p "$out/$mode-a" "$out/$mode-b"
  for run in {0..9}; do
    timeout 60 texlua "$here/lualibs.lua" "$out/$mode-a/names$run" "$mode" || failed=1
    timeout 60 "$lisptex" --luaonly "$here/lualibs.lua" "$out/$mode-b/names$run" "$mode" || failed=1
    for side in a b; do
      if ! cmp -s "$out/$mode-a/names0" "$out/$mode-$side/names$run"; then
        echo "lualibs $mode: run $run of side $side differs from the first of texlua"
        failed=1
      fi
    done
  done
  check "lualibs $mode, 10 runs: $(wc -l <"$out/$mode-a/names0") names" "$out/$mode-a" "$out/$mode-b"
done

echo "${#fonts[@]} fonts, dumps in $out"
exit "$failed"
