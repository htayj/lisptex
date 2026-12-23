"""Regenerate src/eqtb/codes.lisp and src/eqtb/package.lisp exports.

usage: codes.py LUATEX_SOURCE_DIR PRIMITIVES_TXT OUTPUT_DIR
PRIMITIVES_TXT is written by running primitives.tex through `luatex --ini'.
"""
import os
import re
import sys

source, primitives_txt, output = sys.argv[1:4]


def read(name):
    with open(os.path.join(source, "tex", name), encoding="latin-1") as f:
        return f.read()


def strip_comments(text):
    text = re.sub(r"/\*.*?\*/", " ", text, flags=re.S)
    return re.sub(r"//[^\n]*", "", text)


values = {"max_dimen": 0x3FFFFFFF}
groups = {}


def evaluate(expr):
    expr = expr.strip()
    names = set(re.findall(r"[A-Za-z_]\w*", expr))
    if not re.fullmatch(r"[\w\s+\-*()]+", expr) or not names <= values.keys():
        return None
    expr = re.sub(r"\b0+(?=[0-9])", "0o", expr)
    return eval(expr, {"__builtins__": {}}, values)


def load(name):
    text = strip_comments(read(name))
    pending = []
    for m in re.finditer(
        r"typedef enum\s*\{(?P<enum>.*?)\}\s*(?P<ename>\w+)|"
        r"#\s*define\s+(?P<name>\w+)[ \t]+(?P<value>[^\n]+)",
        text,
        flags=re.S,
    ):
        if m.group("name"):
            pending.append((m.group("name"), m.group("value")))
            continue
        counter = 0
        members = groups.setdefault(m.group("ename"), [])
        for item in m.group("enum").split("\n"):
            define = re.match(r"\s*#\s*define\s+(\w+)\s+(\w+)", item)
            if define:
                pending.append(define.groups())
                continue
            for part in item.split(","):
                part = part.strip()
                if not part:
                    continue
                left, _, right = part.partition("=")
                if right:
                    counter = evaluate(right)
                values[left.strip()] = counter
                members.append((left.strip(), counter))
                counter += 1
    progress = True
    resolved = []
    while progress:
        progress = False
        for name_, expr in list(pending):
            value = evaluate(expr)
            if value is not None:
                values[name_] = value
                resolved.append(name_)
                pending.remove((name_, expr))
                progress = True
    return resolved


for header in ("primitive.h", "align.h", "conditional.h", "textoken.h", "extensions.h", "maincontrol.h", "scanning.h"):
    load(header)
load("commands.h")
load("texmath.h")
load("equivalents.h")

commands_text = read("commands.h")
equivalents_text = strip_comments(read("equivalents.h"))


def lisp(name):
    return "+" + name.replace("_", "-").lower() + "+"


def defines(text, pattern):
    return [n for n in re.findall(r"#\s*define\s+(\w+)[ \t]", text) if re.fullmatch(pattern, n)]


sections = []
commands = [n for n, _ in groups["tex_command_code"]]
aliases = [
    n for n in defines(strip_comments(commands_text), r"\w+_cmd") if n in values and n not in commands
]
sections.append(("Command codes", commands + aliases))
sections.append(("Group codes", [n for n, _ in groups["tex_group_codes"]]))
layout_names = (
    r"biggest_reg|number_regs|number_attrs|biggest_char|too_big_char|special_char|number_fonts|"
    r"level_zero|level_one|null_cs|hash_base|frozen_\w+|end_write|font_id_base|"
    r"undefined_control_sequence|\w+_loc|(?!backend)\w+_base|backend_\w+_(?:base|last)|"
    r"etex_pens|glue_pars|tex_int_pars|int_pars|dimen_pars|eqtb_size"
)
layout = [n for n in defines(equivalents_text, layout_names) if n in values]
sections.append(("Table layout", ["hash_size", "hash_prime"] + layout))
save_types = defines(equivalents_text, r"restore_\w+|insert_token|level_boundary|saved_\w+")
sections.append(("Save stack entry types", [n for n in save_types if n in values]))
parameters = [n for n in defines(equivalents_text, r"\w+_code") if n in values]
sections.append(("Parameter codes", parameters))
math_params = [
    n
    for members in groups.values()
    for n, _ in members
    if n.startswith("math_param_") and n not in ("math_param_last",)
]
sections.append(("Math parameters", math_params))
sections.append(("Math styles", [n for n, _ in groups["math_style_subtypes"]]))

mode = {}
with open(primitives_txt, encoding="utf-8") as f:
    for line in f:
        name, command, chr_code = line.rstrip("\n").split("\t")
        if command != "undefined_cs":
            mode[name] = int(chr_code)

rows = []
for origin, name, command, chr_expr, offset in re.findall(
    r'primitive_(\w+)\(\s*"((?:\\.|[^"\\])*)"\s*,\s*(\w+)\s*,\s*(.+?)\s*,\s*([^,]+?)\s*\);',
    strip_comments(read("commands.c").replace('"/"', '"SLASH"')).replace('"SLASH"', '"/"'),
):
    chr_code = mode.get(name)
    if chr_code is None:
        chr_code = evaluate(chr_expr)
    offset_value = evaluate(offset)
    if chr_code is None or offset_value is None:
        sys.exit(f"cannot evaluate {name}: {chr_expr}, {offset}")
    rows.append((name, command, chr_code, offset_value, origin))
missing = set(mode) - {r[0] for r in rows}
if missing:
    sys.exit(f"primitives without a commands.c entry: {sorted(missing)}")

spacing = []
for kind, name, args in re.findall(
    r"(ALL_STYLES|SPLIT_STYLES)\s*\((math_param_\w+_spacing),\s*([^)]*)\)", strip_comments(read("mlist.c"))
):
    codes = [evaluate(a) for a in args.split(",")]
    spacing.append((name, codes[0], codes[-1]))

with open(os.path.join(output, "codes.lisp"), "w", encoding="utf-8") as f:
    f.write(";;;; Generated by generate/codes.py from the LuaTeX sources; do not edit.\n\n")
    f.write("(in-package #:lisptex.eqtb)\n\n")
    f.write("(defmacro define-codes (&rest rows)\n")
    f.write("  `(progn ,@(loop for (name value) in rows collect `(defconstant ,name ,value))))\n")
    for title, names in sections:
        f.write(f"\n;;; {title}\n\n(define-codes\n")
        f.write("\n".join(f"  ({lisp(n)} {values[n]})" for n in names))
        f.write(")\n")
    f.write(
        "\n(defparameter *luatex-primitives*\n"
        "  '(;; name command chr offset origin\n"
    )
    f.write(
        "\n".join(
            '    ("{}" {} {} {} :{})'.format(n, values[c], h, o, g)
            for n, c, h, o, g in rows
        )
    )
    f.write("))\n\n(defparameter *initial-math-spacing*\n  '(;; parameter text-value script-value\n")
    f.write("\n".join(f"    ({values[n]} {t} {s})" for n, t, s in spacing))
    f.write("))\n")

package = os.path.join(output, "package.lisp")
with open(package, encoding="utf-8") as f:
    text = f.read()
exports = "\n".join(
    "   " + " ".join("#:" + lisp(n) for n in names[i : i + 3])
    for _, names in sections
    for i in range(0, len(names), 3)
)
head, _, rest = text.partition("   ;; begin generated codes\n")
_, _, tail = rest.partition("   ;; end generated codes\n")
with open(package, "w", encoding="utf-8") as f:
    f.write(f"{head}   ;; begin generated codes\n{exports}\n   ;; end generated codes\n{tail}")
