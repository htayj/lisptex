#!/usr/bin/env python3
import argparse
import bz2
import calendar
import gzip
import hashlib
import io
import json
import os
import random
import re
import shutil
import sys
import tarfile
import time
import urllib.error
import urllib.parse
import urllib.request
import xml.etree.ElementTree as ET
import zipfile
from pathlib import Path, PurePosixPath

USER_AGENT = "lisptex-corpus-fetch"
ALLOWED_HOST = "export.arxiv.org"
API_URL = "https://export.arxiv.org/api/query"
EPRINT_URL = "https://export.arxiv.org/e-print/{}"
MIN_DELAY_SECONDS = 3.5
HTTP_TIMEOUT_SECONDS = 60

DEFAULT_SEED = 20250101
DEFAULT_CACHE = Path("/home/taylor/.cache/lisptex-tmp/arxiv")
DEFAULT_MANIFEST = Path(__file__).resolve().parent / "manifest.lisp"

SAMPLE_MAX_RAW_BYTES = 15 * 1024 * 1024
FETCH_MAX_RAW_BYTES = 64 * 1024 * 1024
MAX_UNPACK_BYTES = 25 * 1024 * 1024
MAX_UNPACK_FILES = 500

BLOCK_MARKERS = (
    "captcha",
    "recaptcha",
    "access denied",
    "rate exceeded",
    "rate limit",
    "too many requests",
    "temporarily unavailable",
    "verify you are human",
    "forbidden",
    "automated requests",
)

FIELD_QUERIES = {
    "math": "(cat:math.AG OR cat:math.NT OR cat:math.PR OR cat:math.CO OR cat:math.AP OR cat:math.DG OR cat:math.FA OR cat:math.GT OR cat:math.OC OR cat:math.RT)",
    "cs": "(cat:cs.LG OR cat:cs.CV OR cat:cs.CL OR cat:cs.DS OR cat:cs.CR OR cat:cs.PL OR cat:cs.AI OR cat:cs.SE OR cat:cs.DC OR cat:cs.IT)",
    "physics": "(cat:hep-th OR cat:hep-ph OR cat:cond-mat.mes-hall OR cat:cond-mat.str-el OR cat:quant-ph OR cat:astro-ph.CO OR cat:astro-ph.GA OR cat:gr-qc OR cat:physics.optics OR cat:physics.comp-ph)",
    "stat": "(cat:stat.ME OR cat:stat.TH OR cat:stat.ML OR cat:stat.AP OR cat:stat.CO)",
    "econ": "(cat:econ.EM OR cat:econ.GN OR cat:econ.TH)",
    "q-bio": "(cat:q-bio.PE OR cat:q-bio.QM OR cat:q-bio.NC OR cat:q-bio.BM OR cat:q-bio.GN OR cat:q-bio.MN OR cat:q-bio.CB OR cat:q-bio.TO)",
}

STANDARD_ERAS = [
    ((2010, 1), (2012, 12), (2010, 1), (2012, 6)),
    ((2013, 1), (2015, 12), (2013, 1), (2015, 6)),
    ((2016, 1), (2018, 12), (2016, 1), (2018, 6)),
    ((2019, 1), (2021, 12), (2019, 1), (2021, 6)),
    ((2022, 1), (2026, 12), (2022, 6), (2025, 10)),
]

ECON_ERAS = [
    ((2017, 9), (2018, 12), (2017, 9), (2018, 6)),
    ((2019, 1), (2020, 12), (2019, 1), (2020, 6)),
    ((2021, 1), (2022, 12), (2021, 1), (2022, 6)),
    ((2023, 1), (2024, 12), (2023, 1), (2024, 6)),
    ((2025, 1), (2026, 12), (2025, 1), (2025, 9)),
]

PAPERS_PER_ERA = 2


class FetchBlockedError(RuntimeError):
    pass


class UnsafeArchiveError(RuntimeError):
    pass


class CandidateRejected(RuntimeError):
    pass


class ExportOnlyRedirectHandler(urllib.request.HTTPRedirectHandler):
    def __init__(self, client):
        super().__init__()
        self.client = client

    def redirect_request(self, req, fp, code, msg, headers, newurl):
        resolved = urllib.parse.urljoin(req.full_url, newurl)
        parsed = urllib.parse.urlparse(resolved)
        if parsed.hostname != ALLOWED_HOST or parsed.scheme not in ("http", "https"):
            raise FetchBlockedError(f"redirected outside {ALLOWED_HOST}: {resolved}")
        self.client.wait_slot()
        new_req = urllib.request.Request(
            resolved,
            headers={"User-Agent": USER_AGENT, "Accept": "*/*"},
        )
        return new_req


class ArxivClient:
    def __init__(self, delay=MIN_DELAY_SECONDS):
        self.delay = max(3.0, float(delay))
        self.last_request_end = None
        self.request_count = 0
        self.consecutive_404 = 0
        self.opener = urllib.request.build_opener(ExportOnlyRedirectHandler(self))

    def wait_slot(self):
        if self.last_request_end is not None:
            elapsed = time.monotonic() - self.last_request_end
            remaining = self.delay - elapsed
            if remaining > 0:
                time.sleep(remaining)

    def get(self, url, max_bytes=None, allow_404=False):
        parsed = urllib.parse.urlparse(url)
        if parsed.hostname != ALLOWED_HOST:
            raise FetchBlockedError(f"refusing host {parsed.hostname}")
        self.wait_slot()
        req = urllib.request.Request(
            url,
            headers={"User-Agent": USER_AGENT, "Accept": "*/*"},
        )
        try:
            with self.opener.open(req, timeout=HTTP_TIMEOUT_SECONDS) as resp:
                status = getattr(resp, "status", resp.getcode())
                content_type = resp.headers.get("Content-Type", "")
                final_url = resp.geturl()
                chunks = []
                total = 0
                while True:
                    chunk = resp.read(65536)
                    if not chunk:
                        break
                    total += len(chunk)
                    if max_bytes is not None and total > max_bytes:
                        raise CandidateRejected(f"download exceeds {max_bytes} bytes")
                    chunks.append(chunk)
                body = b"".join(chunks)
        except urllib.error.HTTPError as exc:
            snippet = ""
            try:
                snippet = exc.read(512).decode("utf-8", errors="replace")
            except Exception:
                pass
            if exc.code == 404 and allow_404:
                self.consecutive_404 += 1
                if self.consecutive_404 < 2:
                    raise CandidateRejected("e-print 404 (no source/withdrawn)") from exc
            raise FetchBlockedError(
                f"arXiv HTTP {exc.code} for {url}: {exc.reason}; body={snippet!r}"
            ) from exc
        except urllib.error.URLError as exc:
            raise FetchBlockedError(f"arXiv network error for {url}: {exc.reason}") from exc
        finally:
            self.last_request_end = time.monotonic()
            self.request_count += 1

        self.consecutive_404 = 0

        if status != 200:
            raise FetchBlockedError(f"arXiv status {status} for {url}")
        final_host = urllib.parse.urlparse(final_url).hostname
        if final_host != ALLOWED_HOST:
            raise FetchBlockedError(f"unexpected final host {final_host} for {url}")
        lower_ct = content_type.lower()
        head_lower = body[:2048].decode("latin-1", errors="ignore").lower()
        if "text/html" in lower_ct or head_lower.lstrip().startswith(("<!doctype html", "<html")):
            for marker in BLOCK_MARKERS:
                if marker in head_lower:
                    raise FetchBlockedError(
                        f"arXiv block/error page ({marker}) for {url}: {head_lower[:300]!r}"
                    )
            raise FetchBlockedError(
                f"arXiv returned unexpected HTML ({content_type}) for {url}: {head_lower[:300]!r}"
            )
        return body, content_type

    def query_api(self, search_query, start=0, max_results=40):
        params = urllib.parse.urlencode(
            {
                "search_query": search_query,
                "start": str(start),
                "max_results": str(max_results),
                "sortBy": "submittedDate",
                "sortOrder": "ascending",
            }
        )
        url = f"{API_URL}?{params}"
        body, content_type = self.get(url, max_bytes=4 * 1024 * 1024)
        if "xml" not in content_type.lower() and not body.lstrip().startswith(b"<?xml"):
            raise FetchBlockedError(
                f"arXiv API returned non-XML ({content_type}): {body[:300]!r}"
            )
        try:
            root = ET.fromstring(body)
        except ET.ParseError as exc:
            raise FetchBlockedError(f"arXiv API invalid XML: {exc}") from exc
        ns = {
            "atom": "http://www.w3.org/2005/Atom",
            "arxiv": "http://arxiv.org/schemas/atom",
            "opensearch": "http://a9.com/-/spec/opensearch/1.1/",
        }
        entries = []
        for entry in root.findall("atom:entry", ns):
            id_text = (entry.findtext("atom:id", "", ns) or "").strip()
            title_text = (entry.findtext("atom:title", "", ns) or "").strip()
            if "api/errors" in id_text or title_text == "Error":
                summary = (entry.findtext("atom:summary", "", ns) or "").strip()
                raise FetchBlockedError(f"arXiv API error: {summary}")
            match = re.search(r"/abs/([0-9]{4}\.[0-9]{4,5}v[0-9]+)$", id_text)
            if not match:
                continue
            versioned_id = match.group(1)
            base_id = re.sub(r"v[0-9]+$", "", versioned_id)
            published = (entry.findtext("atom:published", "", ns) or "").strip()
            year = int(published[:4]) if len(published) >= 4 and published[:4].isdigit() else 0
            comment = (entry.findtext("arxiv:comment", "", ns) or "").strip()
            has_pdf = any(
                link.attrib.get("title") == "pdf" or link.attrib.get("type") == "application/pdf"
                for link in entry.findall("atom:link", ns)
            )
            entries.append(
                {
                    "id": versioned_id,
                    "base_id": base_id,
                    "year": year,
                    "comment": comment,
                    "has_pdf": has_pdf,
                }
            )
        return entries


def sanitize_relpath(raw_name):
    if not raw_name or "\x00" in raw_name or "\\" in raw_name:
        raise UnsafeArchiveError(f"unsafe path: {raw_name!r}")
    if raw_name.startswith("/"):
        raise UnsafeArchiveError(f"absolute path: {raw_name!r}")
    try:
        raw_name.encode("utf-8")
    except UnicodeEncodeError as exc:
        raise UnsafeArchiveError(f"non-utf8 path: {raw_name!r}") from exc
    raw_parts = raw_name.split("/")
    if ".." in raw_parts:
        raise UnsafeArchiveError(f"parent traversal: {raw_name!r}")
    parts = [p for p in raw_parts if p not in ("", ".")]
    if not parts:
        return None
    if ":" in parts[0]:
        raise UnsafeArchiveError(f"colon in root path component: {raw_name!r}")
    return PurePosixPath(*parts)


def gunzip_bounded(raw, max_bytes):
    out = bytearray()
    with gzip.GzipFile(fileobj=io.BytesIO(raw), mode="rb") as gz:
        while True:
            chunk = gz.read(65536)
            if not chunk:
                break
            if len(out) + len(chunk) > max_bytes:
                raise CandidateRejected("decompressed gzip exceeds size limit")
            out.extend(chunk)
    return bytes(out)


def bunzip2_bounded(raw, max_bytes):
    decomp = bz2.BZ2Decompressor()
    out = bytearray()
    view = memoryview(raw)
    pos = 0
    while pos < len(view):
        chunk = decomp.decompress(view[pos : pos + 65536], max_length=max_bytes - len(out) + 1)
        if len(out) + len(chunk) > max_bytes:
            raise CandidateRejected("decompressed bzip2 exceeds size limit")
        out.extend(chunk)
        pos += 65536
        if decomp.eof:
            break
    return bytes(out)


def write_safe_file(dest_root, relpath, data_stream, remaining_bytes):
    root_real = os.path.realpath(dest_root)
    parent = dest_root.joinpath(*relpath.parts[:-1])
    parent.mkdir(parents=True, exist_ok=True)
    parent_real = os.path.realpath(parent)
    if parent_real != root_real and not parent_real.startswith(root_real + os.sep):
        raise UnsafeArchiveError(f"escaped destination directory: {relpath}")
    dest = parent / relpath.name
    if dest.exists() or dest.is_symlink():
        raise UnsafeArchiveError(f"duplicate or existing path: {relpath}")
    flags = os.O_WRONLY | os.O_CREAT | os.O_EXCL
    if hasattr(os, "O_NOFOLLOW"):
        flags |= os.O_NOFOLLOW
    fd = os.open(dest, flags, 0o644)
    written = 0
    try:
        with os.fdopen(fd, "wb") as out:
            while True:
                chunk = data_stream.read(65536)
                if not chunk:
                    break
                written += len(chunk)
                if written > remaining_bytes:
                    raise CandidateRejected("unpacked archive exceeds size limit")
                out.write(chunk)
    except Exception:
        try:
            dest.unlink()
        except OSError:
            pass
        raise
    return written


def looks_like_latex(payload):
    if b"\x00" in payload:
        return False
    text = payload.decode("latin-1")
    stripped = strip_tex_comments(text)
    return bool(
        re.search(r"\\document(?:class|style)\b", stripped)
        and re.search(r"\\begin\s*\{document\}", stripped)
    )


def unpack_tar(payload, src_dir, max_bytes):
    with tarfile.open(fileobj=io.BytesIO(payload), mode="r:") as tf:
        members = tf.getmembers()
        if not members:
            raise CandidateRejected("empty tar archive")
        file_count = 0
        total_bytes = 0
        seen = set()
        for member in members:
            if member.issym() or member.islnk():
                raise UnsafeArchiveError(f"link member in tar: {member.name!r}")
            if not (member.isfile() or member.isdir()):
                raise UnsafeArchiveError(f"special member in tar: {member.name!r}")
            rel = sanitize_relpath(member.name)
            if rel is None:
                continue
            if rel.parts[0] == "__MACOSX" or rel.name == ".DS_Store":
                continue
            if member.isdir():
                target = src_dir.joinpath(*rel.parts)
                target.mkdir(parents=True, exist_ok=True)
                continue
            file_count += 1
            if file_count > MAX_UNPACK_FILES:
                raise CandidateRejected("too many files in archive")
            key = str(rel)
            if key in seen:
                raise UnsafeArchiveError(f"duplicate tar member: {key!r}")
            seen.add(key)
            stream = tf.extractfile(member)
            if stream is None:
                continue
            total_bytes += write_safe_file(src_dir, rel, stream, max_bytes - total_bytes)
        return file_count, total_bytes


def unpack_zip(payload, src_dir, max_bytes):
    with zipfile.ZipFile(io.BytesIO(payload), mode="r") as zf:
        infos = zf.infolist()
        if not infos:
            raise CandidateRejected("empty zip archive")
        file_count = 0
        total_bytes = 0
        seen = set()
        for info in infos:
            unix_mode = (info.external_attr >> 16) & 0o170000
            if unix_mode == 0o120000:
                raise UnsafeArchiveError(f"symlink in zip: {info.filename!r}")
            rel = sanitize_relpath(info.filename)
            if rel is None:
                continue
            if rel.parts[0] == "__MACOSX" or rel.name == ".DS_Store":
                continue
            if info.is_dir():
                src_dir.joinpath(*rel.parts).mkdir(parents=True, exist_ok=True)
                continue
            file_count += 1
            if file_count > MAX_UNPACK_FILES:
                raise CandidateRejected("too many files in archive")
            key = str(rel)
            if key in seen:
                raise UnsafeArchiveError(f"duplicate zip member: {key!r}")
            seen.add(key)
            with zf.open(info, "r") as stream:
                total_bytes += write_safe_file(src_dir, rel, stream, max_bytes - total_bytes)
        return file_count, total_bytes


def safe_unpack(raw, src_dir, max_bytes=MAX_UNPACK_BYTES):
    src_dir.mkdir(parents=True, exist_ok=True)
    if raw.startswith(b"%PDF-"):
        raise CandidateRejected("pdf-only submission")
    if raw.startswith(b"%!PS"):
        raise CandidateRejected("postscript-only submission")

    if raw.startswith(b"\x1f\x8b"):
        payload = gunzip_bounded(raw, max_bytes)
    elif raw.startswith(b"BZh"):
        payload = bunzip2_bounded(raw, max_bytes)
    else:
        payload = raw

    if payload.startswith(b"%PDF-"):
        raise CandidateRejected("gzipped pdf-only submission")
    if payload.startswith(b"%!PS"):
        raise CandidateRejected("gzipped postscript-only submission")

    is_tar = False
    if len(payload) >= 512:
        try:
            with tarfile.open(fileobj=io.BytesIO(payload), mode="r:") as tf:
                if tf.getmembers():
                    is_tar = True
        except (tarfile.TarError, EOFError, OSError):
            is_tar = False

    if is_tar:
        return unpack_tar(payload, src_dir, max_bytes)
    if payload.startswith(b"PK\x03\x04"):
        return unpack_zip(payload, src_dir, max_bytes)
    if looks_like_latex(payload):
        written = write_safe_file(src_dir, PurePosixPath("paper.tex"), io.BytesIO(payload), max_bytes)
        return 1, written
    raise CandidateRejected("not a LaTeX source archive")


def strip_tex_comments(text):
    out = []
    for line in text.splitlines():
        i = 0
        n = len(line)
        while i < n:
            ch = line[i]
            if ch == "\\" and i + 1 < n:
                i += 2
                continue
            if ch == "%":
                break
            i += 1
        out.append(line[:i])
    return "\n".join(out)


def read_00readme_directives(src_dir):
    toplevels = set()
    ignored = set()
    readme_json = src_dir / "00README.json"
    if readme_json.is_file():
        try:
            data = json.loads(readme_json.read_text(encoding="utf-8", errors="replace"))
            for item in data.get("sources", []):
                fname = item.get("filename")
                usage = item.get("usage")
                if not fname:
                    continue
                fname = fname.lstrip("./")
                if usage == "toplevel":
                    toplevels.add(fname)
                elif usage == "ignore":
                    ignored.add(fname)
        except Exception:
            pass
    for name in ("00README.XXX", "00readme.xxx"):
        path = src_dir / name
        if path.is_file():
            for line in path.read_text(encoding="latin-1", errors="replace").splitlines():
                parts = line.strip().split()
                if len(parts) >= 2:
                    fname = parts[0].lstrip("./")
                    if parts[1].lower() == "toplevelfile":
                        toplevels.add(fname)
                    elif parts[1].lower() == "ignore":
                        ignored.add(fname)
    return toplevels, ignored


def detect_main_tex(src_dir):
    toplevels, ignored = read_00readme_directives(src_dir)
    all_files = []
    for root, dirs, files in os.walk(src_dir):
        dirs.sort()
        files.sort()
        for fname in files:
            full = Path(root) / fname
            rel = full.relative_to(src_dir).as_posix()
            all_files.append((rel, full))

    bbl_stems = set()
    for rel, _ in all_files:
        if rel.lower().endswith(".bbl"):
            bbl_stems.add(rel[:-4])

    candidates = []
    preferred_names = {
        "main.tex",
        "paper.tex",
        "ms.tex",
        "manuscript.tex",
        "article.tex",
        "draft.tex",
    }
    penalty_words = (
        "supp",
        "appendix",
        "response",
        "rebuttal",
        "reply",
        "cover",
        "letter",
        "diff",
        "slide",
        "poster",
        "abstract",
        "table",
        "fig",
    )

    for rel, full in all_files:
        low = rel.lower()
        if not (low.endswith(".tex") or low.endswith(".ltx")):
            continue
        if rel in ignored or PurePosixPath(rel).name in ignored:
            continue
        try:
            raw = full.read_bytes()
        except OSError:
            continue
        if b"\x00" in raw:
            continue
        text = raw.decode("latin-1")
        head = "\n".join(text.splitlines()[:25]).lower()
        if "%auto-ignore" in head:
            continue
        stripped = strip_tex_comments(text)
        if not re.search(r"\\document(?:class|style)\b", stripped):
            continue
        if not re.search(r"\\begin\s*\{document\}", stripped):
            continue

        depth = rel.count("/")
        base = PurePosixPath(rel).name.lower()
        stem = rel[:-4]
        score = 0
        if rel in toplevels or PurePosixPath(rel).name in toplevels:
            score += 1000
        score -= depth * 100
        if stem in bbl_stems:
            score += 60
        if base in preferred_names:
            score += 20
        for word in penalty_words:
            if word in base:
                score -= 40
        includes = len(re.findall(r"\\(?:input|include)\b", stripped))
        candidates.append((score, includes, len(raw), rel))

    if not candidates:
        raise CandidateRejected("no LaTeX main file found")
    candidates.sort(key=lambda item: (-item[0], -item[1], -item[2], item[3]))
    return candidates[0][3]


def month_range(start_ym, end_ym):
    y, m = start_ym
    ey, em = end_ym
    months = []
    while (y, m) <= (ey, em):
        months.append((y, m))
        m += 1
        if m > 12:
            m = 1
            y += 1
    return months


def format_date_range(start_ym, end_ym):
    sy, sm = start_ym
    ey, em = end_ym
    last_day = calendar.monthrange(ey, em)[1]
    return f"[{sy:04d}{sm:02d}010000 TO {ey:04d}{em:02d}{last_day:02d}2359]"


def lisp_string(value):
    escaped = value.replace("\\", "\\\\").replace('"', '\\"')
    return f'"{escaped}"'


def write_manifest(manifest_path, seed, records):
    manifest_path.parent.mkdir(parents=True, exist_ok=True)
    lines = [
        f";;; arXiv sample manifest: {len(records)} LaTeX papers sampled with seed {seed}.",
        ";;; Fields: (:id VERSIONED-ID :field KEYWORD :year YEAR :main RELATIVE-PATH :sha256 HEX)",
        "",
    ]
    for rec in records:
        lines.append(
            f"(:id {lisp_string(rec['id'])} :field :{rec['field']} :year {rec['year']} "
            f":main {lisp_string(rec['main'])} :sha256 {lisp_string(rec['sha256'])})"
        )
    manifest_path.write_text("\n".join(lines) + "\n", encoding="utf-8")


def read_manifest(manifest_path):
    text = manifest_path.read_text(encoding="utf-8")
    pattern = re.compile(
        r'\(:id\s+"([^"]+)"\s+:field\s+:([a-z0-9-]+)\s+:year\s+([0-9]+)\s+'
        r':main\s+"([^"]+)"\s+:sha256\s+"([0-9a-f]{64})"\)'
    )
    records = []
    for line in text.splitlines():
        s = line.strip()
        if not s or s.startswith(";"):
            continue
        m = pattern.fullmatch(s)
        if not m:
            raise ValueError(f"cannot parse manifest line: {s}")
        records.append(
            {
                "id": m.group(1),
                "field": m.group(2),
                "year": int(m.group(3)),
                "main": m.group(4),
                "sha256": m.group(5),
            }
        )
    return records


def ensure_paper_downloaded(
    client, cache_dir, paper_id, expected_sha256=None, max_raw=SAMPLE_MAX_RAW_BYTES, allow_404=False
):
    paper_dir = cache_dir / paper_id
    raw_path = paper_dir / "raw"
    src_dir = paper_dir / "src"

    if raw_path.is_file() and src_dir.is_dir():
        raw = raw_path.read_bytes()
        digest = hashlib.sha256(raw).hexdigest()
        if expected_sha256 is not None and digest != expected_sha256:
            raise RuntimeError(
                f"cached SHA-256 mismatch for {paper_id}: got {digest}, expected {expected_sha256}"
            )
        main_tex = detect_main_tex(src_dir)
        return digest, main_tex, False

    url = EPRINT_URL.format(urllib.parse.quote(paper_id, safe=""))
    raw, _ = client.get(url, max_bytes=max_raw, allow_404=allow_404)
    digest = hashlib.sha256(raw).hexdigest()
    if expected_sha256 is not None and digest != expected_sha256:
        raise RuntimeError(
            f"downloaded SHA-256 mismatch for {paper_id}: got {digest}, expected {expected_sha256}"
        )

    cache_dir.mkdir(parents=True, exist_ok=True)
    staging = cache_dir / f".staging-{paper_id}-{os.getpid()}-{int(time.time() * 1000)}"
    staging.mkdir(parents=True, exist_ok=False)
    try:
        (staging / "raw").write_bytes(raw)
        staging_src = staging / "src"
        safe_unpack(raw, staging_src, max_bytes=MAX_UNPACK_BYTES)
        main_tex = detect_main_tex(staging_src)
        if paper_dir.exists():
            shutil.rmtree(paper_dir)
        staging.rename(paper_dir)
        return digest, main_tex, True
    except Exception:
        shutil.rmtree(staging, ignore_errors=True)
        raise


def cmd_probe(args):
    client = ArxivClient(delay=args.delay)
    q = f"{FIELD_QUERIES['math']} AND submittedDate:[201006010000 TO 201012312359]"
    entries = client.query_api(q, start=0, max_results=5)
    print(f"probe ok: {len(entries)} entries returned")
    for e in entries:
        print(f"  {e['id']} ({e['year']})")
    return 0


def cmd_sample(args):
    rng = random.Random(args.seed)
    client = ArxivClient(delay=args.delay)
    cache_dir = Path(args.cache)
    manifest_path = Path(args.manifest)

    selected = []
    seen_base_ids = set()
    skipped = {}
    target_per_era = args.per_era

    def record_skip(reason):
        skipped[reason] = skipped.get(reason, 0) + 1

    for field, cat_query in FIELD_QUERIES.items():
        eras = ECON_ERAS if field == "econ" else STANDARD_ERAS
        for era_start, era_end, pick_start, pick_end in eras:
            months = month_range(pick_start, pick_end)
            chosen_start = rng.choice(months)
            date_clause = format_date_range(chosen_start, era_end)
            query = f"{cat_query} AND submittedDate:{date_clause}"
            print(
                f"[query] field={field} era={era_start[0]}-{era_end[0]} window={chosen_start[0]}-{chosen_start[1]:02d}..{era_end[0]}-{era_end[1]:02d}",
                flush=True,
            )
            entries = client.query_api(query, start=0, max_results=40)
            if len(entries) < 8:
                fallback_clause = format_date_range(era_start, era_end)
                entries = client.query_api(
                    f"{cat_query} AND submittedDate:{fallback_clause}",
                    start=0,
                    max_results=40,
                )
            rng.shuffle(entries)
            picked = 0
            for entry in entries:
                if picked >= target_per_era:
                    break
                if entry["base_id"] in seen_base_ids:
                    record_skip("duplicate-crosslist")
                    continue
                if not entry.get("has_pdf", True):
                    record_skip("no-pdf-link")
                    continue
                if "withdrawn" in entry["comment"].lower():
                    record_skip("withdrawn-comment")
                    continue
                paper_id = entry["id"]
                try:
                    digest, main_tex, fetched = ensure_paper_downloaded(
                        client,
                        cache_dir,
                        paper_id,
                        max_raw=SAMPLE_MAX_RAW_BYTES,
                        allow_404=True,
                    )
                except (CandidateRejected, UnsafeArchiveError) as exc:
                    reason = str(exc)
                    record_skip(reason)
                    print(f"  [skip] {paper_id}: {reason}", flush=True)
                    continue
                seen_base_ids.add(entry["base_id"])
                rec = {
                    "id": paper_id,
                    "field": field,
                    "year": entry["year"],
                    "main": main_tex,
                    "sha256": digest,
                }
                selected.append(rec)
                picked += 1
                tag = "fetched" if fetched else "cached"
                print(
                    f"  [ok {len(selected)}/60] {paper_id} ({field} {entry['year']}) main={main_tex} ({tag})",
                    flush=True,
                )
            if picked < target_per_era:
                raise RuntimeError(
                    f"only found {picked}/{target_per_era} LaTeX papers for {field} {era_start[0]}-{era_end[0]}"
                )

    write_manifest(manifest_path, args.seed, selected)
    stats = {
        "seed": args.seed,
        "count": len(selected),
        "requests": client.request_count,
        "skipped": skipped,
    }
    stats_path = cache_dir / "sample-stats.json"
    stats_path.write_text(json.dumps(stats, indent=2, sort_keys=True) + "\n", encoding="utf-8")
    print(f"wrote {len(selected)} papers to {manifest_path} ({client.request_count} requests)")
    if skipped:
        print(f"skipped candidates: {json.dumps(skipped, sort_keys=True)}")
    return 0


def cmd_fetch(args):
    manifest_path = Path(args.manifest)
    cache_dir = Path(args.cache)
    records = read_manifest(manifest_path)
    client = ArxivClient(delay=args.delay)
    fetched_count = 0
    cached_count = 0
    for rec in records:
        if args.ids and not any(part in rec["id"] for part in args.ids):
            continue
        paper_id = rec["id"]
        digest, _, fetched = ensure_paper_downloaded(
            client,
            cache_dir,
            paper_id,
            expected_sha256=rec["sha256"],
            max_raw=FETCH_MAX_RAW_BYTES,
        )
        main_path = cache_dir / paper_id / "src" / rec["main"]
        if not main_path.is_file():
            raise RuntimeError(f"manifest main file missing after unpack: {main_path}")
        if fetched:
            fetched_count += 1
            print(f"[fetched] {paper_id} sha256={digest[:12]}...", flush=True)
        else:
            cached_count += 1
    print(f"ready: {fetched_count} fetched, {cached_count} cached in {cache_dir}")
    return 0


def cmd_verify(args):
    manifest_path = Path(args.manifest)
    cache_dir = Path(args.cache)
    records = read_manifest(manifest_path)
    missing = 0
    for rec in records:
        paper_dir = cache_dir / rec["id"]
        raw_path = paper_dir / "raw"
        main_path = paper_dir / "src" / rec["main"]
        if not raw_path.is_file() or not main_path.is_file():
            print(f"MISSING {rec['id']}")
            missing += 1
            continue
        digest = hashlib.sha256(raw_path.read_bytes()).hexdigest()
        if digest != rec["sha256"]:
            print(f"BAD HASH {rec['id']}: {digest} != {rec['sha256']}")
            missing += 1
    if missing:
        print(f"{missing} papers failed verification")
        return 1
    print(f"verified {len(records)} papers in {cache_dir}")
    return 0


def cmd_report(args):
    papers = []
    seen = set()
    for path_str in args.summaries:
        data = json.loads(Path(path_str).read_text(encoding="utf-8"))
        for p in data.get("papers", []):
            if p["id"] not in seen:
                seen.add(p["id"])
                papers.append(p)
    if args.manifest and Path(args.manifest).is_file():
        order = {rec["id"]: idx for idx, rec in enumerate(read_manifest(Path(args.manifest)))}
        papers.sort(key=lambda p: order.get(p["id"], 999999))

    if args.out:
        out_data = {
            "total": len(papers),
            "papers": papers,
        }
        Path(args.out).write_text(json.dumps(out_data, indent=2) + "\n", encoding="utf-8")

    ok_papers = [p for p in papers if p["ref_status"] == "ok"]
    fail_papers = [p for p in papers if p["ref_status"] != "ok"]

    def summarize(group):
        verdicts = ["identical", "same-structure", "same-pixels", "different", "broken"]
        counts = {v: 0 for v in verdicts}
        term_ok = 0
        log_ok = 0
        both_ok = 0
        clean_all = 0
        ref_s = 0.0
        subj_s = 0.0
        for p in group:
            v = p["verdict"]
            counts[v] = counts.get(v, 0) + 1
            if p["terminal_agree"]:
                term_ok += 1
            if p["log_agree"]:
                log_ok += 1
            if p["terminal_agree"] and p["log_agree"]:
                both_ok += 1
            if p["clean"]:
                clean_all += 1
            ref_s += float(p.get("ref_seconds") or 0.0)
            subj_s += float(p.get("subj_seconds") or 0.0)
        return counts, term_ok, log_ok, both_ok, clean_all, ref_s, subj_s

    print("| Group | Papers | identical | same-structure | same-pixels | different | broken | term agree | log agree | all clean | ref s | lisptex s |")
    print("|---|---:|---:|---:|---:|---:|---:|---:|---:|---:|---:|---:|")
    for label, group in [("LuaLaTeX ok", ok_papers), ("LuaLaTeX failing", fail_papers), ("Total", papers)]:
        counts, term_ok, log_ok, _, clean_all, ref_s, subj_s = summarize(group)
        print(
            f"| {label} | {len(group)} | {counts['identical']} | {counts['same-structure']} | "
            f"{counts['same-pixels']} | {counts['different']} | {counts['broken']} | "
            f"{term_ok}/{len(group)} | {log_ok}/{len(group)} | {clean_all}/{len(group)} | "
            f"{ref_s:.1f} | {subj_s:.1f} |"
        )

    tex_exts = (".sty", ".cls", ".def", ".fd", ".clo", ".cfg", ".bbx", ".cbx", ".lbx", ".ldf", ".lco", ".bst", ".tex", ".tfm", ".map", ".enc")
    missing_pkg = {}
    missing_other = {}
    for p in papers:
        for fname in set(p.get("missing_files") or []):
            if fname.lower().endswith(tex_exts):
                missing_pkg[fname] = missing_pkg.get(fname, 0) + 1
            else:
                missing_other[fname] = missing_other.get(fname, 0) + 1
    if missing_pkg:
        print("\n### Packages/classes missing in flake")
        print("| File | Papers |")
        print("|---|---:|")
        for fname, count in sorted(missing_pkg.items(), key=lambda kv: (-kv[1], kv[0])):
            print(f"| `{fname}` | {count} |")
    if missing_other:
        print("\n### Other missing files (images/eps-converted/etc.)")
        print("| File | Papers |")
        print("|---|---:|")
        for fname, count in sorted(missing_other.items(), key=lambda kv: (-kv[1], kv[0])):
            print(f"| `{fname}` | {count} |")

    if args.table:
        print("\n### Per-paper table")
        print("| ID | Field | Year | LuaLaTeX | Pages | Verdict | PDF | Term | Log | Ref s | Lisptex s | Divergences |")
        print("|---|---|---:|---|---:|---|---|---|---|---:|---:|---|")
        for p in papers:
            ll = "ok" if p["ref_status"] == "ok" else f"{p['ref_status']}({p['ref_code']})"
            divs = ", ".join(p.get("divergences") or []) or "-"
            print(
                f"| `{p['id']}` | {p['field']} | {p['year']} | {ll} | {p['ref_pages']} | "
                f"{p['verdict']} | {p['pdf_verdict']} | {'ok' if p['terminal_agree'] else 'diff'} | "
                f"{'ok' if p['log_agree'] else 'diff'} | {p['ref_seconds']:.1f} | "
                f"{p['subj_seconds']:.1f} | {divs} |"
            )
    return 0


def main():
    parser = argparse.ArgumentParser(description="Sample and fetch arXiv LaTeX sources.")
    sub = parser.add_subparsers(dest="cmd", required=True)

    p_probe = sub.add_parser("probe")
    p_probe.add_argument("--delay", type=float, default=MIN_DELAY_SECONDS)

    p_sample = sub.add_parser("sample")
    p_sample.add_argument("--seed", type=int, default=DEFAULT_SEED)
    p_sample.add_argument("--per-era", type=int, default=PAPERS_PER_ERA)
    p_sample.add_argument("--delay", type=float, default=MIN_DELAY_SECONDS)
    p_sample.add_argument("--cache", default=str(DEFAULT_CACHE))
    p_sample.add_argument("--manifest", default=str(DEFAULT_MANIFEST))

    p_fetch = sub.add_parser("fetch")
    p_fetch.add_argument("--delay", type=float, default=MIN_DELAY_SECONDS)
    p_fetch.add_argument("--cache", default=str(DEFAULT_CACHE))
    p_fetch.add_argument("--manifest", default=str(DEFAULT_MANIFEST))
    p_fetch.add_argument("ids", nargs="*")

    p_verify = sub.add_parser("verify")
    p_verify.add_argument("--cache", default=str(DEFAULT_CACHE))
    p_verify.add_argument("--manifest", default=str(DEFAULT_MANIFEST))

    p_report = sub.add_parser("report")
    p_report.add_argument("--manifest", default=str(DEFAULT_MANIFEST))
    p_report.add_argument("--out", default=None)
    p_report.add_argument("--table", action="store_true")
    p_report.add_argument("summaries", nargs="+")

    args = parser.parse_args()
    try:
        if args.cmd == "probe":
            return cmd_probe(args)
        if args.cmd == "sample":
            return cmd_sample(args)
        if args.cmd == "fetch":
            return cmd_fetch(args)
        if args.cmd == "verify":
            return cmd_verify(args)
        if args.cmd == "report":
            return cmd_report(args)
    except FetchBlockedError as exc:
        print(f"STOPPED (arXiv error or block): {exc}", file=sys.stderr)
        return 3
    return 0


if __name__ == "__main__":
    sys.exit(main())
