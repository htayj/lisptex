#!/usr/bin/env python3
import gzip
import io
import os
import shutil
import tarfile
import tempfile
import unittest
import zipfile
from pathlib import Path

import fetch


def make_tar_bytes(entries):
    buf = io.BytesIO()
    with tarfile.open(fileobj=buf, mode="w:") as tf:
        for item in entries:
            kind = item[0]
            name = item[1]
            info = tarfile.TarInfo(name=name)
            if kind == "file":
                data = item[2]
                info.size = len(data)
                info.mode = item[3] if len(item) > 3 else 0o644
                tf.addfile(info, io.BytesIO(data))
            elif kind == "symlink":
                info.type = tarfile.SYMTYPE
                info.linkname = item[2]
                tf.addfile(info)
            elif kind == "hardlink":
                info.type = tarfile.LNKTYPE
                info.linkname = item[2]
                tf.addfile(info)
            elif kind == "dir":
                info.type = tarfile.DIRTYPE
                tf.addfile(info)
    return buf.getvalue()


class TestSafeUnpack(unittest.TestCase):
    def setUp(self):
        tmp_base = os.environ.get("TMPDIR", "/home/taylor/.cache/lisptex-tmp")
        Path(tmp_base).mkdir(parents=True, exist_ok=True)
        self.tmpdir = Path(tempfile.mkdtemp(prefix="arxiv-test-", dir=tmp_base))

    def tearDown(self):
        shutil.rmtree(self.tmpdir, ignore_errors=True)

    def test_rejects_absolute_path(self):
        raw = gzip.compress(make_tar_bytes([("file", "/etc/passwd", b"x")]))
        with self.assertRaises(fetch.UnsafeArchiveError):
            fetch.safe_unpack(raw, self.tmpdir / "src")

    def test_rejects_dotdot(self):
        raw = gzip.compress(make_tar_bytes([("file", "a/../../escape.tex", b"x")]))
        with self.assertRaises(fetch.UnsafeArchiveError):
            fetch.safe_unpack(raw, self.tmpdir / "src")

    def test_rejects_symlink(self):
        raw = gzip.compress(make_tar_bytes([("symlink", "bad", "/etc/passwd")]))
        with self.assertRaises(fetch.UnsafeArchiveError):
            fetch.safe_unpack(raw, self.tmpdir / "src")

    def test_rejects_hardlink(self):
        raw = gzip.compress(
            make_tar_bytes([("file", "a.tex", b"x"), ("hardlink", "b.tex", "a.tex")])
        )
        with self.assertRaises(fetch.UnsafeArchiveError):
            fetch.safe_unpack(raw, self.tmpdir / "src")

    def test_rejects_zip_symlink(self):
        buf = io.BytesIO()
        with zipfile.ZipFile(buf, "w") as zf:
            info = zipfile.ZipInfo("link.tex")
            info.external_attr = (0o120777 << 16)
            zf.writestr(info, "/etc/passwd")
        with self.assertRaises(fetch.UnsafeArchiveError):
            fetch.safe_unpack(buf.getvalue(), self.tmpdir / "src")

    def test_strips_executable_bit_and_leading_dot(self):
        tex = b"\\documentclass{article}\n\\begin{document}\nhi\n\\end{document}\n"
        raw = gzip.compress(make_tar_bytes([("file", "./run.sh", b"#!/bin/sh\n", 0o755), ("file", "./ms.tex", tex, 0o755)]))
        src = self.tmpdir / "src"
        fetch.safe_unpack(raw, src)
        mode = (src / "run.sh").stat().st_mode & 0o777
        self.assertEqual(mode, 0o644)
        self.assertEqual(fetch.detect_main_tex(src), "ms.tex")

    def test_rejects_pdf_only(self):
        with self.assertRaises(fetch.CandidateRejected):
            fetch.safe_unpack(b"%PDF-1.7\n...", self.tmpdir / "src")

    def test_single_gzipped_tex(self):
        tex = b"\\documentclass{article}\n\\begin{document}\nhello\n\\end{document}\n"
        src = self.tmpdir / "src"
        fetch.safe_unpack(gzip.compress(tex), src)
        self.assertEqual(fetch.detect_main_tex(src), "paper.tex")

    def test_detect_main_prefers_00readme_and_ignores_auto_ignore(self):
        src = self.tmpdir / "src"
        src.mkdir()
        (src / "00README.XXX").write_text("real.tex toplevelfile\n", encoding="utf-8")
        (src / "main.tex").write_text(
            "%auto-ignore\n\\documentclass{article}\n\\begin{document}x\\end{document}\n",
            encoding="utf-8",
        )
        (src / "real.tex").write_text(
            "\\documentclass{article}\n\\begin{document}y\\end{document}\n",
            encoding="utf-8",
        )
        self.assertEqual(fetch.detect_main_tex(src), "real.tex")


if __name__ == "__main__":
    unittest.main()
