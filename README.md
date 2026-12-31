# image-backend-lisp

Pure Common Lisp backend for [`image-protocol`](https://github.com/egao1980/image-protocol) (`stack-image`), part of [cl-stack](https://github.com/egao1980/cl-stack). No native code. Brief: [`cl-stack/docs/capabilities/image.md`](https://github.com/egao1980/cl-stack/blob/main/docs/capabilities/image.md) ([cl-stack#275](https://github.com/egao1980/cl-stack/issues/275)).

```lisp
(asdf:load-system "image-backend-lisp")        ; registers itself
(stack-image:decode-image #p"photo.png")        ; ⇒ #S(IMAGE :WIDTH … :FORMAT :RGBA …)
(stack-image:decode-frames #p"anim.gif")        ; composited frames + loop count
(stack-image:encode-image image :jpeg :quality 85)
```

| Format | Decode | Encode |
|--------|--------|--------|
| PNG | Own codec: every colour type and bit depth (1–16), all five filters, Adam7, `PLTE` / `tRNS`, `gAMA`, `iCCP`. 16-bit samples are rounded to 8 | [zpng](https://github.com/xach/zpng) (salza2 deflate, one level: `:compression-level` is accepted and has no effect) |
| APNG | Own codec: `acTL` / `fcTL` / `fdAT`, dispose none / background / previous, blend source / over | — |
| BMP | Own codec: core to V5 headers, 1/4/8-bit palettes, 16/24/32-bit RGB and BITFIELDS (alpha mask honoured; 32-bit BI_RGB alpha used unless all zero). RLE is refused | Own: 24-bit, or 32-bit V4 BITFIELDS when the image has alpha |
| JPEG | [cl-jpeg](https://github.com/sharplispers/cl-jpeg): baseline and progressive, gray and YCbCr (CMYK is refused) | cl-jpeg baseline; `:quality` scales the Annex K tables as libjpeg does; `:subsampling` `:444` / `:422` / `:420` (default); `:progressive` gives `image-option-ignored` |
| GIF | [skippy](https://github.com/xach/skippy) for LZW, own compositor (transparent background, restore-previous), NETSCAPE loop count | Not yet (needs a quantiser): `image-unsupported-format` |
| ICO | PNG entries and DIB entries (1 to 32 bits with the AND mask). `decode-image` gives the largest, `decode-frames` every image | Every image as an RGBA PNG, 1 to 256 pixels a side |
| ICNS | PNG chunks (`icp4`–`icp6`, `ic07`–`ic14`) and ARGB chunks (`ic04`, `ic05`). JPEG 2000 and the packed RGB chunks from before 10.5 (`is32`, `il32`, `ih32`, `it32`) signal `image-unsupported-feature`; in `decode-frames` the restart `continue` leaves the image out | The types `iconutil` writes: ARGB for 16 `ic04` and 32 `ic05`, PNG for 64 `ic12`, 128 `ic07`, 256 `ic08`, 512 `ic09`, 1024 `ic10`; with `:retina t` also `ic11` (32), `ic13` (256) and `ic14` (512) |

Priority 40, below [`image-backend-stb`](https://github.com/egao1980/image-backend-stb) (50): with both loaded, stb decodes unless `stack-image:*backend-preference*` says otherwise.

## Untrusted input

- `check-dimensions` / `check-frames` run before any pixel buffer is allocated. GIF frame sizes are checked from our own block walk before skippy allocates them.
- Every zlib stream (IDAT, `fdAT`, `iCCP`) is inflated through `compression-protocol` with `:max-output` set to the size the header implies. A 64 MiB zlib bomb in a 16 × 16 PNG stops after 784 bytes (the test checks under 8 MiB consed and 2 s).
- Truncated input signals `image-truncated`, damage `image-corrupt`, a bad CRC the warning `image-crc-mismatch` (decoding continues). Only `image-error` conditions escape: a deterministic mutational fuzz over every fixture checks that, with a 5 s bound per case.
- cl-jpeg compiles its codec at `(safety 0)`. On SBCL this system's `.asd` compiles cl-jpeg with a safety floor of 1 (ASDF's around-compile hook, `sb-ext:restrict-compiler-policy`), into its own `safety-1/` fasl directory, so a cached unchecked build is never reused. Load this system before anything else loads cl-jpeg.

## Compatibility notes

- APNG `blend_op` OVER is straight-alpha Porter-Duff over, as the APNG spec says. Pillow pastes with the source alpha as a mask, which also blends the alpha channel (50 % blue over opaque red gives alpha 191 in Pillow, 255 here). The fixture records the spec result.
- GIF restore-background clears to transparent, as browsers do.
- ICO entries are PNG at every size, not only 256: Windows reads them since Vista, and one form is less to get wrong. The .NET Framework's `Icon(path, 256, 256)` returns a smaller image, for Pillow's files too; `LoadImage` does not.
- ICNS: 16 and 32 pixels are not written as PNG (`icp4`, `icp5`), because macOS' `iconutil` takes the data there for packed RGB and extracts noise. The colours in `ic04` and `ic05` are not premultiplied. `iconutil -c iconset` changes the colours of these two on the way out, those of its own files too: it divides them by the alpha, so half-transparent images come out too light. `sips` (ImageIO) shows them as they are, and for the same opaque pixels both chunks have the octets `iconutil` writes. `iconutil` also cuts off `ic04` and `ic05` data that does not compress; such a file is read with the missing samples as 0. Pillow 11.3 does not read `ic04` and `ic05`; it finds 32 pixels in `ic11`.
- A 32-bit DIB entry whose alpha is all zero uses its AND mask, as in Windows. Pillow gives a transparent image.

## Tests

```sh
cl-repo test
```

The written icon files are read back by Pillow (where `uv` is on PATH), by Windows' `LoadImage` and by macOS' `sips` and `iconutil`, each where it is available; `scripts/make-icon-fixtures.py` writes the ICO fixtures.

Fixtures and expected pixels come from `scripts/make-fixtures.py` (Pillow is the oracle: exact for lossless formats, PSNR > 35 dB for JPEG).

## License

MIT. zpng, skippy, cl-jpeg and salza2 are BSD-licensed and installed from `ghcr.io/egao1980/cl-systems`.
