# lisptex

> [!WARNING]
> **lisptex is experimental and not ready for use.** It is a research project. It can crash, produce
> wrong output, and change without notice, and there are no releases. For real documents, use
> [LuaLaTeX](https://www.luatex.org/) from TeX Live.

lisptex is a rewrite of the LuaTeX engine in Common Lisp. The goal is full parity with LuaLaTeX:
the same document should give the same log, the same auxiliary files and the same PDF.

LaTeX itself is not rewritten. The unmodified LaTeX kernel, `luaotfload`, `fontspec` and other
packages from TeX Live run on top of the engine. Some parts are C libraries linked in rather than
rewritten, among them Lua, MetaPost (`mplib`), HarfBuzz and LuaTeX's font loader.

## Status

LuaTeX 1.22.0 from TeX Live 2025 is the reference, and nearly every test runs both engines and
compares the results. As of December 2026:

- **Test documents:** all 1603 match. Most are the LaTeX project's own regression tests.
- **Generated documents:** 130 families of randomly generated programs show no difference.
- **arXiv papers:** 58 of 60 sampled papers give an identical PDF. One of the others prints the
  engine's name in the PDF, and one crashes LuaTeX.

This says nothing about documents and packages outside those tests.

### Known problems

- **Slower than LuaLaTeX:** about 1.3 times its time over a set of 16 small documents, and about
  twice on real papers.
- **More memory:** 1.9 to 2.9 times as much as LuaLaTeX.
- **Large program file:** around 300 MB.
- **Not implemented:** `tex.run_boot`, and part of `node.usedlist`.
- **Rare crash:** SBCL's garbage collector has crashed for a reason not yet found.
- **Platform:** only tested on x86-64 Linux.
- **Security:** no security review has been done. Do not run it on documents you do not trust.

Next is work on speed and memory; see the [roadmap](docs/ROADMAP.md).

## Building

You need [Nix](https://nixos.org/) with flakes enabled. The development shell brings SBCL, the
pinned TeX Live and everything else. The first start downloads several gigabytes and takes a while.

```sh
nix develop
scripts/test/build.sh
```

This writes `build/lisptex`.

## Trying it

Inside `nix develop`, in a directory with a document `hello.tex`, build the LaTeX format once and
then run the document. Replace `/path/to/lisptex` with your checkout:

```sh
LISPTEX=/path/to/lisptex/build/lisptex
$LISPTEX --ini --engine=luahbtex --progname=lualatex --jobname=lualatex \
  --interaction=nonstopmode lualatex.ini
$LISPTEX --engine=luahbtex --progname=lualatex --fmt=./lualatex hello.tex
```

## Testing

Inside `nix develop`:

```sh
scripts/test/run-all.sh lisptex-linebreak    # the tests of one module
scripts/test/corpus.sh minimal               # one document, compared with LuaLaTeX
scripts/test/corpus.sh --tag=latex           # all LaTeX documents
```

The `make` targets call `agent-job`, a resource limiter on the author's machine, unless they run
inside `nix develop`.

## Layout

| Path | Contents |
| --- | --- |
| `src/` | the engine, one directory and ASDF system per module |
| `tests/` | unit and property tests of the modules, and generated TeX programs |
| `harness/` | runs both engines and compares logs, node lists, DVI and PDF; test documents |
| `docs/` | roadmap, conventions, and a report on each piece of work |

The reports in `docs/reports/` are working notes. Each describes the state at the time it was
written, and some mention paths and tools of the author's machine.

## License

Copyright (C) 2026 Taylor (htayj)

lisptex is free software: you can redistribute it and/or modify it under the terms of the GNU
General Public License as published by the Free Software Foundation, either version 2 of the
License, or (at your option) any later version. It comes without any warranty. See
[LICENSE](LICENSE).

Much of lisptex is ported from the C sources of LuaTeX, which is copyright Taco Hoekwater and the
LuaTeX team and has the same license. LuaTeX builds on TeX by Donald E. Knuth and pdfTeX by
Hàn Thế Thành. The C libraries fetched during the build keep their own licenses.

lisptex is not affiliated with the LuaTeX or LaTeX projects.
