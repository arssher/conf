#!/usr/bin/env python3
"""Build Ubuntu Mono derivative Math: Ubuntu Mono with the maths symbols it lacks.

Ubuntu Mono has no glyphs for most mathematical symbols: arrows, operators
like the quantifiers and the logical connectives, brackets like the angle
ones. Apps fill them in from other fonts, wider ones as a rule, and
monospaced text goes out of line. This adds them from Iosevka Term, whose
cells are as wide as Ubuntu Mono's, half an em.

Iosevka draws narrower and taller, so each glyph is scaled, separately
across and up, to the proportions of Ubuntu Mono's own: letter-like symbols
to its capitals, operators to its < and ≤, brackets to its [ and (, and
arrows only in height. Shapes keep their size, which Ubuntu Mono has nothing
to match by. The few glyphs Iosevka Term draws two cells wide, long arrows
mostly, are squeezed into one. Iosevka's weights are a step heavier than the
style they fill, Medium for Regular and Heavy for Bold, to make up for the
scaling down.

The new family is named the way the Ubuntu Font Licence names a derivative.
Both licences forbid distributing a font that holds parts of both, so it is
built on each machine and never published.

usage: ubuntu-mono-math.py UBUNTU_MONO_DIR OUT_DIR [CACHE_DIR]

UBUNTU_MONO_DIR holds UbuntuMono-{Regular,Bold,Italic,BoldItalic}.ttf. The
Iosevka Term files, of the pinned release, are fetched into CACHE_DIR,
~/.cache/ubuntu-mono-math by default: about 50 MB out of the release's 170 MB
zip, read by ranges. Needs fontTools.
"""

import hashlib
import math
import os
import statistics
import sys
import urllib.request
import zipfile

from fontTools.misc.transform import Transform
from fontTools.pens.recordingPen import DecomposingRecordingPen
from fontTools.pens.transformPen import TransformPen
from fontTools.pens.ttGlyphPen import TTGlyphPen
from fontTools.ttLib import TTFont
from fontTools.ttLib.tables._c_m_a_p import CmapSubtable

FAMILY = "Ubuntu Mono derivative Math"
PS_FAMILY = "UbuntuMonoDerivativeMath"
IOSEVKA_VERSION = "34.9.2"
IOSEVKA_ZIP = (f"https://github.com/be5invis/Iosevka/releases/download/v{IOSEVKA_VERSION}/"
               f"PkgTTF-IosevkaTerm-{IOSEVKA_VERSION}.zip")
# Ubuntu Mono file -> the Iosevka Term file to fill it from, and its sha256.
STYLES = {
    "UbuntuMono-Regular.ttf":
        ("IosevkaTerm-Medium.ttf", "172d1d271f7b0e3efd4ade56b40043964b23525f2dd77b41251ee3f6bd09c9cb"),
    "UbuntuMono-Bold.ttf":
        ("IosevkaTerm-Heavy.ttf", "d87b87d71e6a2a9da979959d4d8165828107ebcb3043f5481c7db1f08f86a090"),
    "UbuntuMono-Italic.ttf":
        ("IosevkaTerm-MediumItalic.ttf", "bcebed4e519eaf74b6f54663a6729e368dd1122540e244854f8b24f24053a3e1"),
    "UbuntuMono-BoldItalic.ttf":
        ("IosevkaTerm-HeavyItalic.ttf", "b3a828dcd8177c9fac3b83babf5a20d425abcb7ea783b0a353cf54a3642048ae"),
}
# The blocks to fill, and the kind of glyph in each.
BLOCKS = [
    (0x2070, 0x209F, "letter"),  # superscripts and subscripts
    (0x2100, 0x214F, "letter"),  # letterlike symbols: ℕ ℤ ℝ ℓ
    (0x2190, 0x21FF, "arrow"),  # arrows
    (0x2200, 0x22FF, "op"),  # mathematical operators: ∧ ∨ ⊢ ≡
    (0x2300, 0x23FF, "op"),  # miscellaneous technical
    (0x25A0, 0x25FF, "shape"),  # geometric shapes: □ ◇ ▸
    (0x27C0, 0x27EF, "op"),  # miscellaneous mathematical symbols-A
    (0x27F0, 0x27FF, "arrow"),  # supplemental arrows-A: ⟶ ⟹
    (0x2900, 0x297F, "arrow"),  # supplemental arrows-B
    (0x2980, 0x29FF, "op"),  # miscellaneous mathematical symbols-B
    (0x2A00, 0x2AFF, "op"),  # supplemental mathematical operators
    (0x1D400, 0x1D7FF, "letter"),  # mathematical alphanumerics: 𝕜 𝔸 𝓒
]
LETTERS = {0x2200, 0x2201, 0x2203, 0x2204}  # ∀ ∁ ∃ ∄, drawn as capitals
BRACKETS = {  # ⌈ ⌉ ⌊ ⌋, ⟦ ⟧ ⟨ ⟩ ⟪ ⟫, ⦃ ⦄ and the like
    *range(0x2308, 0x230C), 0x2329, 0x232A, 0x27C5, 0x27C6, *range(0x27E6, 0x27F0),
    *range(0x2983, 0x2999), *range(0x29D8, 0x29DC), 0x29FC, 0x29FD,
}
CELL = 500
MAX_INK = 475  # the widest a glyph may grow by scaling; a wider one keeps its width


class RangeFile:
    """A remote file, read by HTTP ranges, enough for zipfile."""

    def __init__(self, url):
        with urllib.request.urlopen(urllib.request.Request(url, method="HEAD")) as r:
            self.url, self.size = r.url, int(r.headers["Content-Length"])
        self.pos, self.buf_start, self.buf = 0, 0, b""

    def seekable(self):
        return True

    def tell(self):
        return self.pos

    def seek(self, offset, whence=0):
        self.pos = {0: offset, 1: self.pos + offset, 2: self.size + offset}[whence]
        return self.pos

    def read(self, n=-1):
        n = min(self.size - self.pos if n < 0 else n, self.size - self.pos)
        if n <= 0:
            return b""
        if not self.buf_start <= self.pos <= self.pos + n <= self.buf_start + len(self.buf):
            end = min(self.pos + max(n, 4 << 20), self.size) - 1  # read ahead 4 MiB
            req = urllib.request.Request(self.url, headers={"Range": f"bytes={self.pos}-{end}"})
            with urllib.request.urlopen(req) as r:
                self.buf_start, self.buf = self.pos, r.read()
        start = self.pos - self.buf_start
        data = self.buf[start:start + n]
        self.pos += len(data)
        return data


def sha256(path):
    with open(path, "rb") as f:
        return hashlib.sha256(f.read()).hexdigest()


def fetch_iosevka(cache_dir):
    """The Iosevka Term files, fetched into cache_dir where missing or changed."""
    os.makedirs(cache_dir, exist_ok=True)
    wanted = {name: digest for name, digest in STYLES.values()}
    missing = [n for n, d in wanted.items()
               if not os.path.exists(os.path.join(cache_dir, n)) or sha256(os.path.join(cache_dir, n)) != d]
    if missing:
        print(f"fetching {', '.join(missing)} from Iosevka {IOSEVKA_VERSION}")
        archive = zipfile.ZipFile(RangeFile(IOSEVKA_ZIP))
        for name in missing:
            path = os.path.join(cache_dir, name)
            with archive.open(name) as src, open(path + ".part", "wb") as dst:
                dst.write(src.read())
            if sha256(path + ".part") != wanted[name]:
                os.remove(path + ".part")
                sys.exit(f"{name}: sha256 mismatch, not the pinned Iosevka {IOSEVKA_VERSION}")
            os.replace(path + ".part", path)
    return cache_dir


def kind(cp, block_kind):
    return "letter" if cp in LETTERS else "bracket" if cp in BRACKETS else block_kind


def bounds(font, ch):
    glyf = font["glyf"]
    g = glyf[font.getBestCmap()[ord(ch)]]
    g.recalcBounds(glyf)
    return g.xMin, g.yMin, g.xMax, g.yMax


def fit(base, donor):
    """Per kind of glyph: the scale across and up, and the heights it is anchored at."""
    def ratio(refs, lo, hi):
        return statistics.median((bounds(base, c)[hi] - bounds(base, c)[lo]) /
                                 (bounds(donor, c)[hi] - bounds(donor, c)[lo]) for c in refs)

    def middle(font, ch):
        return sum(bounds(font, ch)[1::2]) / 2

    sx = ratio("HNE=+", 0, 2)  # Ubuntu Mono's letters and operators are equally wide
    op_sy = ratio("<>≤×", 1, 3)
    axis_d, axis_b = middle(donor, "+"), middle(base, "+")  # the maths axis
    return {
        "letter": (sx, ratio("HNE", 1, 3), 0, 0),
        "op": (sx, op_sy, axis_d, axis_b),
        "bracket": (sx, ratio("[(", 1, 3), middle(donor, "["), middle(base, "[")),
        "arrow": (1.0, (op_sy + 1) / 2, axis_d, axis_b),
        "shape": (1.0, 1.0, axis_d, axis_b),
    }


def glyph_transform(params, glyph_kind, advance, width, skew_base, skew_donor):
    sx, sy, ay_d, ay_b = params
    if glyph_kind == "shape":  # evenly, so a square stays one
        sx = sy = min(sx, MAX_INK / width)
    elif advance > CELL:  # squeezed into one cell
        sx = min(sx, MAX_INK / width)
    elif width * sx > MAX_INK:
        sx = max(1.0, MAX_INK / width)
    # Unslant by the donor's italic angle about the anchor, scale about the
    # anchor and the cells' centres, and slant again by the base's angle.
    c = sy * skew_base - sx * skew_donor
    return Transform(sx, 0, c, sy, CELL / 2 - sx * advance / 2 - c * ay_d, ay_b - sy * ay_d)


def build(base_path, donor_path, out_path):
    base, donor = TTFont(base_path), TTFont(donor_path)
    assert base["head"].unitsPerEm == donor["head"].unitsPerEm == 1000
    params = fit(base, donor)

    def slant(font):
        return math.tan(math.radians(-font["post"].italicAngle))

    have, donor_cmap = base.getBestCmap(), donor.getBestCmap()
    donor_glyphs, donor_glyf = donor.getGlyphSet(), donor["glyf"]
    glyf, hmtx = base["glyf"], base["hmtx"]
    order = base.getGlyphOrder()
    names = set(order)
    added = {}
    for lo, hi, block_kind in BLOCKS:
        for cp in range(lo, hi + 1):
            if cp in have or cp not in donor_cmap:
                continue
            dname = donor_cmap[cp]
            advance = donor["hmtx"][dname][0]
            dglyph = donor_glyf[dname]
            dglyph.recalcBounds(donor_glyf)
            if advance not in (CELL, 2 * CELL) or not hasattr(dglyph, "xMin"):
                continue
            glyph_kind = kind(cp, block_kind)
            transform = glyph_transform(params[glyph_kind], glyph_kind, advance, dglyph.xMax - dglyph.xMin,
                                        slant(base), slant(donor))
            recording = DecomposingRecordingPen(donor_glyphs)
            donor_glyphs[dname].draw(recording)
            pen = TTGlyphPen(None)
            recording.replay(TransformPen(pen, transform))
            glyph = pen.glyph()  # without the donor's hinting, which works only in the donor
            name = f"uni{cp:04X}" if cp <= 0xFFFF else f"u{cp:05X}"
            while name in names:
                name += ".math"
            names.add(name)
            order.append(name)
            glyf[name] = glyph
            glyph.recalcBounds(glyf)
            hmtx[name] = (CELL, glyph.xMin)
            added[cp] = name
    base.setGlyphOrder(order)
    glyf.glyphOrder = order

    for table in base["cmap"].tables:
        if table.isUnicode():
            table.cmap.update({cp: n for cp, n in added.items() if cp <= 0xFFFF or table.format in (12, 13)})
    if any(cp > 0xFFFF for cp in added) and not any(t.format == 12 for t in base["cmap"].tables):
        everything = {**base.getBestCmap(), **added}
        for platform, encoding in ((0, 4), (3, 10)):
            table = CmapSubtable.newSubtable(12)
            table.platformID, table.platEncID, table.language, table.cmap = platform, encoding, 0, everything
            base["cmap"].tables.append(table)

    for tag in ("DSIG", "VDMX"):  # a signature and pixel extents, both stale now
        if tag in base:
            del base[tag]
    base["OS/2"].recalcUnicodeRanges(base)

    for record in base["name"].names:
        text = record.toUnicode()
        if record.nameID in (1, 3, 4, 16):
            text = text.replace("Ubuntu Mono", FAMILY)
        elif record.nameID == 6:
            text = text.replace("UbuntuMono", PS_FAMILY)
        elif record.nameID == 5:
            text = f"{text}; symbols from Iosevka Term {IOSEVKA_VERSION}"
        else:
            continue
        record.string = text
    base["name"].setName("Ubuntu Mono with maths symbols from Iosevka Term (SIL Open Font License 1.1), "
                         "built locally; not for distribution.", 10, 3, 1, 0x409)
    base.save(out_path)
    print(f"{os.path.basename(out_path)}: {len(added)} glyphs from {os.path.basename(donor_path)}")


def main():
    if len(sys.argv) not in (3, 4):
        sys.exit(__doc__)
    base_dir, out_dir = sys.argv[1:3]
    cache_dir = sys.argv[3] if len(sys.argv) == 4 else os.path.expanduser("~/.cache/ubuntu-mono-math")
    donor_dir = fetch_iosevka(cache_dir)
    os.makedirs(out_dir, exist_ok=True)
    for base_file, (donor_file, _) in STYLES.items():
        build(os.path.join(base_dir, base_file), os.path.join(donor_dir, donor_file),
              os.path.join(out_dir, base_file.replace("UbuntuMono", PS_FAMILY)))


if __name__ == "__main__":
    main()
