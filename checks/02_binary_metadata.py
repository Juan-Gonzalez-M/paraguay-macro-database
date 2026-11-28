#!/usr/bin/env python3
"""Check 02: binary, Office, PDF and image files, symlinks and metadata-carrying junk.

Usage: python3 -I checks/02_binary_metadata.py [file_list]
The published repository is text only. Any binary-like file is a hit
(`binary_file`); Office/PDF/image files additionally report which embedded
metadata fields are present (`office_metadata`, `pdf_metadata`, `image_metadata`)
without printing their values. AppleDouble (`._*`) files and files starting with
the AppleDouble/AppleSingle magic carry extended attributes (`xattr_junk`).
Tracked symlinks are `symlink`. Hits: file:0:rule. Exit 1 on any hit.
"""
import os
import re
import sys
import zipfile

sys.path.insert(0, os.path.dirname(os.path.abspath(__file__)))
import common  # noqa: E402

APPLE_MAGIC = (b"\x00\x05\x16\x07", b"\x00\x05\x16\x00")
OOXML = (".xlsx", ".xlsm", ".xlsb", ".docx", ".pptx")


def tag(xml, name):
    m = re.search(r"<(?:\w+:)?%s[^>]*>(.*?)</(?:\w+:)?%s>" % (name, name), xml, re.S)
    return m.group(1).strip() if m else ""


def ooxml_flags(full):
    """Names of non-empty metadata fields (values never returned)."""
    flags = []
    with zipfile.ZipFile(full) as z:
        names = z.namelist()
        core = z.read("docProps/core.xml").decode("utf8", "ignore") if "docProps/core.xml" in names else ""
        app = z.read("docProps/app.xml").decode("utf8", "ignore") if "docProps/app.xml" in names else ""
        wb = z.read("xl/workbook.xml").decode("utf8", "ignore") if "xl/workbook.xml" in names else ""
        for k in ("creator", "lastModifiedBy"):
            if tag(core, k):
                flags.append(k)
        for k in ("Company", "Manager"):
            if tag(app, k):
                flags.append(k)
        if re.search(r'absPath[^>]*url="[^"]+"', wb):
            flags.append("absPath")
        if re.search(r'<sheet [^>]*state="(?:hidden|veryHidden)"', wb):
            flags.append("hidden_sheets")
        if any(n.startswith("xl/externalLinks/") for n in names):
            flags.append("external_links")
        if any(re.match(r"(xl|word|ppt)/(comments|threadedComments)", n) for n in names):
            flags.append("comments")
        if "docProps/custom.xml" in names:
            flags.append("custom_props")
        if any(n.endswith("vbaProject.bin") for n in names):
            flags.append("vba")
    return flags


def main():
    root, files = common.main_args()
    rep = common.Reporter()
    for path in files:
        full = os.path.join(root, path)
        base = os.path.basename(path)
        low = path.lower()
        if os.path.islink(full):
            rep.hit(path, 0, "symlink", path)
            continue
        if not os.path.isfile(full):
            continue
        with open(full, "rb") as fh:
            head = fh.read(8192)
        if base.startswith("._") or head.startswith(APPLE_MAGIC) or base in (".DS_Store", "Icon\r"):
            rep.hit(path, 0, "xattr_junk", path)
        is_bin = low.endswith(common.BINARY_EXT) or b"\0" in head
        if not is_bin:
            continue
        rep.hit(path, 0, "binary_file", path)
        try:
            if low.endswith(OOXML):
                if ooxml_flags(full):
                    rep.hit(path, 0, "office_metadata", path)
            elif low.endswith(".pdf"):
                data = open(full, "rb").read()
                if re.search(rb"/(Author|Creator|Producer|Title)\s*\(", data) or b"<x:xmpmeta" in data:
                    rep.hit(path, 0, "pdf_metadata", path)
            elif low.endswith((".png", ".jpg", ".jpeg", ".gif", ".tif", ".tiff", ".heic", ".webp", ".svg")):
                data = open(full, "rb").read(200000)
                if re.search(rb"Exif|GPS|<x:xmpmeta|tEXt|iTXt", data):
                    rep.hit(path, 0, "image_metadata", path)
        except Exception:  # noqa: BLE001
            rep.hit(path, 0, "unreadable_binary", path)
    return rep.finish()


if __name__ == "__main__":
    sys.exit(main())
