# x-pdfvf: virtual fonts and other follow-ups in the PDF back end

| Item | Result |
|---|---|
| 1. `so:font-used` from the PDF back end | Called when a font gets its object |
| 2. `(:image ref)` in packets | Placed as LuaTeX does; the engine must implement `packet-image` |
| 3. The other packet commands | `scale` and rules in `node` differed; both fixed |
| 4. Key of the file name of included PDFs (for m9-enginepdf) | `PTEX.InfoDict` without `ptexprefix`, `PTEX_FileName` with it |
| 5. Image files on the terminal and in the log (for m9-enginepdf) | `note-file` with `:image`, then `note-file-end` |
| 6. `pdf.registerannot` of a plain object (for m9-enginepdf) | No longer written as an annotation |

## For the engine

- **`pb:packet-image host reference`** (new) must return the `lisptex.pdfimage` image that a registry reference stands for. The engine needs an `img` library for it. Until then an `image` command stops the run with an error of kind `vf`; before, it was ignored.
- **`pb:note-file host :image path`** is called right before an image is written, **`pb:note-file-end host :image`** (new) right after. They are LuaTeX's `report_start_file` and `report_stop_file`, and warnings can come between them. For the other kinds `note-file` is still the whole report. The path is empty for an image made from a stream. In draft mode images are not written and not noted.
- **`pb:register-annotation backend number`** (new) is `pdf.registerannot` without its argument checks.
- **`pb:*current-file*`** is now set only while `define-image` reads a file. Images that come through `install-image`, and the writing of all images, have no `(file ...)` in their warnings, as in LuaTeX.
- With 4 to 6 in place, m9-enginepdf can drop its workarounds for them.

## 1. First use of a font

LuaTeX sets `font_used` in `pdf_use_font`, which `pdf_init_font` calls. That happens at the first character placed, or earlier if `includechars`, `\pdffeedback fontname` or `fontobjnum`, or their Lua versions ask for the font.

**Virtual fonts:** the font of the character that is really placed is marked, so the base font. A virtual font is marked only if one of its characters has no packet or stands for itself. If a font shares the object of another, the font itself is marked, not the one it shares with.

Two differences found on the way are fixed:

- `fontattr` brought the font into use, which allocated an object for it.
- When fonts share an object, characters that the font owning it lacks are now lost, as in LuaTeX.

## 2 and 3. Packet commands

| Command | Finding |
|---|---|
| `image` | Reads and scales the image if needed, gives it an object at its first use, and places it at the position. It does not move the position |
| `scale` | LuaTeX does not scale, but writes the font and the text matrix again. Was ignored |
| `node` | `process_rule` is not used for rules in it: user rules vanish and math rules are plain. Was used |
| `pdf`, `pdf` with `mode`, `special`, `lua`, `nop` | Were right |

An unknown command is now the error "invalid DVI command (2)". In DVI mode nothing changed; a check with one `pdf` literal showed that LuaTeX finishes the DVI file normally.

`scale` sets two flags of `lisptex-pdfpage` with `page::`, since that module does not export them.

## Tests

`tests/pdfbackend/packets.lisp` runs the same Lua text on both sides, ours through `lisptex-fontlib` and a small `img.new`. The test system therefore depends on `lisptex-fontlib` now. PDF files are compared by octets, together with warnings, statistics and noted image files.

| Test | Covers |
|---|---|
| `random-virtual-fonts-make-the-same-files` | Two fonts, one using the other, with every command and the `vf` functions, images of all kinds, expansion, four directions, random `\pdfvariable`s. `LISPTEX_PDFBACKEND_VF_RUNS` (25) |
| `each-packet-command-is-that-of-luatex` | 35 fixed cases, all of which must give a file |
| `packet-commands-that-end-the-run` | 6 cases in which both sides stop |
| `rules-in-packets-do-not-reach-process-rule` | Rules of subtypes 4, 5 and 8 |
| `fonts-are-used-from-their-first-character-on` | Item 1: the fonts that are used after each of 11 steps |
| `file-names-of-included-pages` | Item 4: `imageaddfilename` 0, 1 and 2, `ptexprefix` 0 and 1, `suppressoptionalinfo` |
| `image-files-are-noted-when-they-are-written` | Item 5; every random document compares the notes as well |
| `registered-objects-are-not-written-as-annotations` | Item 6 |

Both sides stopping shows only that both stop, not that the messages agree.

`vf.image` needs a registry reference, which LuaTeX does not reveal, so the test finds one by trying numbers. It therefore always places the first image of a case.

## Test run

    LISPTEX_PDFBACKEND_RUNS=300 LISPTEX_PDFBACKEND_VF_RUNS=400

    lisptex-pdfbackend   Passed: 1594  Failed: 0
    lisptex-shipout      Passed: 105   Failed: 0
    lisptex-fontlib      Passed: 154   Failed: 0

    380 files of 400 virtual fonts compared

In the other 20 cases both sides stopped. Before that, after `scripts/test/build.sh` and with `LISPTEX_ENGINE_TRIALS=10`:

    lisptex-pdfimage     Passed: 133   Failed: 0
    lisptex-pdfe         Passed: 46    Failed: 0
    lisptex-engine       Passed: 132   Failed: 0

After the engine run only tests and the line breaks in `src/shipout/package.lisp` changed. The engine has no PDF output on this branch, so its run shows only that nothing broke.

Environment: the repo flake, through the machine-wide slot, with `TMPDIR=/home/taylor/.cache/lisptex-tmp`.

## Known gaps

- **Exif warnings of JPEG files:** LuaTeX warns with the tag `readjpg` when Exif and JFIF resolutions differ, when it reads the file and again when it writes it. `src/pdfimage/jpeg.lisp` has no such warnings. It was outside the brief; the tests leave these warnings out of the comparison of image notes.
- **Reserved annotations that are registered but never placed:** nothing is written for them. LuaTeX uses whatever is in its memory.
- **Empty literals:** `{'pdf', ''}` makes LuaTeX write over the end of the packet, since it reserves no room for the length. Ours writes an empty literal. The random packets have none.
- **Not tested:** draft mode, and images made from a stream.

This replaces two statements in `m9-pdfparity.md`: the file name no longer has the key `PTEX.FileName`, and `*current-file*` is not set while an image is written.
