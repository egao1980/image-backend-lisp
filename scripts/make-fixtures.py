#!/usr/bin/env python3
"""Fixtures + expected pixels for image-backend-lisp, with Pillow as oracle.
Hand-written PNGs exercise what Pillow's writer doesn't (every filter type,
Adam7, low bit depths, tRNS, CRC damage, bombs). Writes tests/fixtures/."""
import io, os, struct, sys, zlib
from PIL import Image

OUT = sys.argv[1]
exp = []

def w(name, data):
    open(os.path.join(OUT, name), "wb").write(data)

def entry(name, img, kind="exact", psnr=None, frames=None, loop=None):
    if frames is None:
        frames = [img]
    parts = []
    for f in frames:
        f = f.convert("RGBA")
        parts.append('(:width %d :height %d :rgba "%s"%s)' % (
            f.width, f.height, f.tobytes().hex(),
            (" :delay %d" % f.info.get("duration", 0)) if len(frames) > 1 else ""))
    exp.append('(:name "%s" :kind :%s%s%s :frames (%s))' % (
        name, kind, (" :psnr %d" % psnr) if psnr else "",
        (" :loop %d" % loop) if loop is not None else "", " ".join(parts)))

def chunk(t, d):
    return struct.pack(">I", len(d)) + t + d + struct.pack(">I", zlib.crc32(t + d) & 0xffffffff)

def png(w_, h, depth, ctype, rows_bytes, interlace=0, extra=b"", idat=None):
    raw = idat if idat is not None else zlib.compress(rows_bytes)
    return (b"\x89PNG\r\n\x1a\n" + chunk(b"IHDR", struct.pack(">IIBBBBB", w_, h, depth, ctype, 0, 0, interlace))
            + extra + chunk(b"IDAT", raw) + chunk(b"IEND", b""))

def paeth(a, b, c):
    p = a + b - c; pa, pb, pc = abs(p - a), abs(p - b), abs(p - c)
    return a if pa <= pb and pa <= pc else (b if pb <= pc else c)

def filt(rows, bpp, ftypes):
    """Apply the given PNG filter types (cycled) to raw scanlines."""
    out, prev = b"", bytes(len(rows[0]))
    for i, row in enumerate(rows):
        f = ftypes[i % len(ftypes)]; enc = bytearray()
        for x, v in enumerate(row):
            a = row[x - bpp] if x >= bpp else 0; b = prev[x]; c = prev[x - bpp] if x >= bpp else 0
            pred = [0, a, b, (a + b) // 2, paeth(a, b, c)][f]
            enc.append((v - pred) & 0xff)
        out += bytes([f]) + bytes(enc); prev = row
    return out

# --- Pillow-written basics ---------------------------------------------------
rgb = Image.new("RGB", (5, 4))
rgb.putdata([((x * 50) % 256, (y * 60) % 256, (x * y * 20) % 256) for y in range(4) for x in range(5)])
for name, mode in [("rgb.png", "RGB"), ("rgba.png", "RGBA"), ("gray.png", "L"), ("gray-alpha.png", "LA"),
                   ("palette.png", "P")]:
    im = rgb.convert(mode) if mode != "RGBA" else rgb.convert("RGBA")
    if mode == "RGBA": im.putalpha(Image.linear_gradient("L").resize((5, 4)))
    if mode == "LA": im = Image.merge("LA", (rgb.convert("L"), Image.linear_gradient("L").resize((5, 4))))
    buf = io.BytesIO(); im.save(buf, "PNG"); w(name, buf.getvalue()); entry(name, Image.open(io.BytesIO(buf.getvalue())))

# --- hand-written PNGs -------------------------------------------------------
rows = [bytes(rgb.tobytes()[y * 15:(y + 1) * 15]) for y in range(4)]
data = png(5, 4, 8, 2, filt(rows, 3, [0, 1, 2, 3, 4]))
w("filters.png", data); entry("filters.png", Image.open(io.BytesIO(data)))

# Adam7: interlaced 8×8 RGB written by hand.
big = Image.new("RGB", (8, 8)); big.putdata([((x * 30) & 255, (y * 30) & 255, ((x + y) * 15) & 255) for y in range(8) for x in range(8)])
px = big.load(); passes = [(0, 0, 8, 8), (4, 0, 8, 8), (0, 4, 4, 8), (2, 0, 4, 4), (0, 2, 2, 4), (1, 0, 2, 2), (0, 1, 1, 2)]
stream = b""
for (x0, y0, dx, dy) in passes:
    for y in range(y0, 8, dy):
        line = b"".join(bytes(px[x, y]) for x in range(x0, 8, dx))
        if line: stream += b"\x00" + line
data = png(8, 8, 8, 2, None, interlace=1, idat=zlib.compress(stream))
w("adam7.png", data); entry("adam7.png", big)

# 16-bit RGB: 0, 32768, 65535 per channel → 0, 128, 255.
r16 = b"\x00" + struct.pack(">HHHHHH", 0, 32768, 65535, 65535, 0, 32768)
data = png(2, 1, 16, 2, r16)
w("rgb16.png", data)
exp.append('(:name "rgb16.png" :kind :exact :frames ((:width 2 :height 1 :rgba "%s")))' % bytes([0, 128, 255, 255, 255, 0, 128, 255]).hex())

# 1-, 2-, 4-bit gray.
for depth, vals in [(1, [0, 1, 1, 0, 1]), (2, [0, 1, 2, 3, 2]), (4, [0, 5, 10, 15, 7])]:
    bits = "".join(format(v, "0%db" % depth) for v in vals); bits += "0" * (-len(bits) % 8)
    row = b"\x00" + bytes(int(bits[i:i + 8], 2) for i in range(0, len(bits), 8))
    data = png(5, 1, depth, 0, row); name = "gray%d.png" % depth
    w(name, data); entry(name, Image.open(io.BytesIO(data)))

# Palette + tRNS (index 1 half transparent).
plte = chunk(b"PLTE", bytes([255, 0, 0, 0, 255, 0, 0, 0, 255])) + chunk(b"tRNS", bytes([255, 128]))
data = png(3, 1, 8, 3, b"\x00" + bytes([0, 1, 2]), extra=plte)
w("palette-trns.png", data); entry("palette-trns.png", Image.open(io.BytesIO(data)))

# CRC damage: decodes, with an IMAGE-CRC-MISMATCH warning.
good = open(os.path.join(OUT, "rgb.png"), "rb").read()
i = good.index(b"IDAT") + 4; bad = bytearray(good); j = i + struct.unpack(">I", good[i - 8:i - 4])[0]
bad[j] ^= 0xff; w("bad-crc.png", bytes(bad)); entry("bad-crc.png", Image.open(io.BytesIO(good)))

# Hostile.
w("bomb-header.png", png(50000, 50000, 8, 2, b"", idat=b""))
w("zlib-bomb.png", png(16, 16, 8, 2, None, idat=zlib.compress(b"\x00" * (64 * 1024 * 1024))))
w("truncated.png", good[: len(good) // 2])

# --- APNG (Pillow writes and composites) ----------------------------------------
f1 = Image.new("RGBA", (4, 4), (255, 0, 0, 255)); f2 = Image.new("RGBA", (4, 4), (0, 0, 255, 128))
f3 = Image.new("RGBA", (4, 4), (0, 255, 0, 255))
buf = io.BytesIO()
f1.save(buf, "PNG", save_all=True, append_images=[f2, f3], duration=[100, 200, 300], loop=0, disposal=[0, 1, 0], blend=[0, 1, 0])
w("anim.apng", buf.getvalue())
ap = Image.open(io.BytesIO(buf.getvalue())); frames = []
for k in range(ap.n_frames):
    ap.seek(k); fr = ap.convert("RGBA"); fr.info["duration"] = ap.info.get("duration", 0); frames.append(fr)
# Pillow blends APNG_BLEND_OP_OVER as paste(mask=alpha), which also blends
# the alpha channel (128 over opaque red → alpha 191). The APNG spec blends
# with PNG alpha compositing (straight-alpha over): 128 over 255 is opaque.
fr = frames[1]
fr.putdata([(r, g, b, 255) for (r, g, b, a) in fr.getdata()])
entry("anim.apng", None, frames=frames, loop=0)

# --- GIF with disposal ------------------------------------------------------------
g1 = Image.new("RGBA", (4, 4), (255, 0, 0, 255)); g2 = Image.new("RGBA", (4, 4), (0, 0, 0, 0)); g2.paste((0, 255, 0, 255), (1, 1, 3, 3))
g3 = Image.new("RGBA", (4, 4), (0, 0, 255, 255))
buf = io.BytesIO()
g1.save(buf, "GIF", save_all=True, append_images=[g2, g3], duration=[100, 200, 300], loop=0, disposal=[1, 2, 1])
w("anim.gif", buf.getvalue())
gi = Image.open(io.BytesIO(buf.getvalue())); frames = []
for k in range(gi.n_frames):
    gi.seek(k); fr = gi.convert("RGBA"); fr.info["duration"] = gi.info.get("duration", 0); frames.append(fr)
entry("anim.gif", None, frames=frames, loop=0)

# --- BMP ---------------------------------------------------------------------------
for name, im in [("rgb24.bmp", rgb), ("rgba32.bmp", rgb.convert("RGBA"))]:
    buf = io.BytesIO(); im.save(buf, "BMP"); w(name, buf.getvalue()); entry(name, Image.open(io.BytesIO(buf.getvalue())))

# --- JPEG (compared by PSNR) ---------------------------------------------------------
grad = Image.new("RGB", (32, 24)); grad.putdata([(x * 8, y * 10, 128) for y in range(24) for x in range(32)])
for name, kw in [("baseline.jpg", {}), ("progressive.jpg", {"progressive": True}), ("gray.jpg", {})]:
    im = grad.convert("L") if name == "gray.jpg" else grad
    buf = io.BytesIO(); im.save(buf, "JPEG", quality=92, **kw); w(name, buf.getvalue())
    entry(name, Image.open(io.BytesIO(buf.getvalue())), kind="psnr", psnr=35)

open(os.path.join(OUT, "expected.sexp"), "w").write(
    ";;;; GENERATED by scripts/make-fixtures.py (Pillow %s is the oracle).\n" % Image.__version__ + "\n".join(exp) + "\n")
print(len(exp), "fixtures")
