"""What Pillow reads from an ICO or ICNS file. Run by tests/icon-tools-test.lisp.

    uv run --with pillow==11.3.0 python -I scripts/icon-reference.py FILE PIXELS

Prints "width height" for each image, smallest first, and writes their RGBA
pixels one after another to PIXELS."""
import sys

from PIL import Image

path, out = sys.argv[1:]
image = Image.open(path)
images = []
for size in image.info["sizes"]:
    if image.format == "ICO":
        images.append(image.ico.getimage(size).convert("RGBA"))
    else:
        images.append(image.icns.getimage(size).convert("RGBA"))
images.sort(key=lambda i: i.size)
with open(out, "wb") as f:
    for one in images:
        print(one.width, one.height)
        f.write(one.tobytes())
