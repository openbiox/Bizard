#!/usr/bin/env python3
"""Regression test for scripts/compress-images.sh.

Builds synthetic fixtures covering every input class the optimizer must
distinguish (truecolor RGB/RGBA PNG, indexed PNG, grayscale PNG, JPEG and
a JPEG mislabelled with a .png extension), runs the script twice, and
asserts:

  * no file ever grows and dimensions never change;
  * lossless-only inputs stay pixel-identical (and keep their palette);
  * one-time pngquant inputs keep alpha exact and visible pixels close;
  * the second run is a byte-for-byte no-op (idempotence).

Usage:
  python3 scripts/test-compress-images.py
"""

import hashlib
import math
import shutil
import subprocess
import sys
import tempfile
from pathlib import Path

from PIL import Image, ImageChops, ImageDraw

ROOT = Path(__file__).resolve().parent.parent
SCRIPT = ROOT / "scripts" / "compress-images.sh"
WIDTH, HEIGHT = 320, 240


def sha256(path):
    return hashlib.sha256(path.read_bytes()).hexdigest()


def make_fixtures(directory):
    rgb = Image.new("RGB", (WIDTH, HEIGHT))
    pixels = rgb.load()
    for y in range(HEIGHT):
        for x in range(WIDTH):
            if ((x // 16) + (y // 16)) % 2 == 0:
                pixels[x, y] = (255, 255, 255)
            else:
                pixels[x, y] = (
                    x * 255 // (WIDTH - 1),
                    y * 255 // (HEIGHT - 1),
                    (x + y) * 255 // (WIDTH + HEIGHT - 2),
                )
    rgb.save(directory / "truecolor_rgb.png")

    rgba = rgb.convert("RGBA")
    mask = Image.new("L", (WIDTH, HEIGHT), 0)
    ImageDraw.Draw(mask).ellipse((80, 40, 240, 200), fill=255)
    rgba.putalpha(mask)
    rgba.save(directory / "truecolor_rgba.png")

    rgb.quantize(colors=64).save(directory / "indexed_64.png")
    rgb.convert("L").save(directory / "gray.png")
    rgb.save(directory / "photo.jpg", format="JPEG", quality=98, subsampling=0)
    rgb.save(directory / "mislabeled_jpeg.png", format="JPEG", quality=95)


def pixel_psnr(before, after, alpha_mask=None):
    before_rgba = before.convert("RGBA")
    after_rgba = after.convert("RGBA")
    sse = 0
    count = 0
    for p0, p1 in zip(before_rgba.getdata(), after_rgba.getdata()):
        if alpha_mask is not None and p0[3] == 0:
            continue
        for channel in range(3):
            delta = p0[channel] - p1[channel]
            sse += delta * delta
        count += 3
    if sse == 0:
        return math.inf
    mse = sse / count
    return 10 * math.log10(255 ** 2 / mse)


def main():
    with tempfile.TemporaryDirectory(prefix="bizard-compress-test-") as tmp:
        tmp = Path(tmp)
        originals = tmp / "originals"
        work = tmp / "work"
        originals.mkdir()
        make_fixtures(originals)
        shutil.copytree(originals, work)
        names = sorted(p.name for p in originals.iterdir())

        before_hashes = {name: sha256(originals / name) for name in names}
        before_sizes = {name: (originals / name).stat().st_size for name in names}

        run1 = subprocess.run(["bash", str(SCRIPT), str(work)], capture_output=True, text=True)
        if run1.returncode != 0:
            sys.exit(f"first run failed:\n{run1.stdout}\n{run1.stderr}")
        after1_hashes = {name: sha256(work / name) for name in names}

        run2 = subprocess.run(["bash", str(SCRIPT), str(work)], capture_output=True, text=True)
        if run2.returncode != 0:
            sys.exit(f"second run failed:\n{run2.stdout}\n{run2.stderr}")
        after2_hashes = {name: sha256(work / name) for name in names}

        assert "Files optimized (strictly smaller): 0" in run2.stdout, run2.stdout
        assert "errors: 0" in run2.stdout, run2.stdout
        assert "Files optimized (strictly smaller): 0" not in run1.stdout, run1.stdout

        for name in names:
            before_path, after_path = originals / name, work / name
            assert (after_path).stat().st_size <= before_sizes[name], f"{name} grew"
            assert after1_hashes[name] == after2_hashes[name], f"{name} changed on second run"

            before = Image.open(before_path)
            before.load()
            after = Image.open(after_path)
            after.load()
            assert before.size == after.size, f"{name} dimensions changed"

            if name in ("photo.jpg", "mislabeled_jpeg.png", "gray.png"):
                diff = ImageChops.difference(before.convert("RGB"), after.convert("RGB"))
                assert diff.getbbox() is None, f"{name} lossless path changed pixels"
            elif name == "indexed_64.png":
                assert before.mode == after.mode == "P"
                assert len(before.getpalette()) == len(after.getpalette())
                diff = ImageChops.difference(before.convert("RGBA"), after.convert("RGBA"))
                assert diff.getbbox() is None, "indexed PNG changed pixels"
            elif name == "truecolor_rgb.png":
                assert pixel_psnr(before, after) >= 35.0, "RGB quality below 35 dB"
            elif name == "truecolor_rgba.png":
                alpha_diff = ImageChops.difference(
                    before.getchannel("A"), after.convert("RGBA").getchannel("A")
                )
                assert alpha_diff.getbbox() is None, "alpha channel changed"
                assert pixel_psnr(before, after, alpha_mask=True) >= 35.0, "RGBA quality below 35 dB"

            print(f"ok  {name:<24} {before_sizes[name]:>7} -> {after_path.stat().st_size:>7} bytes")

        print("compress-images.sh: all assertions passed (idempotent, lossless-safe, smaller-only)")


if __name__ == "__main__":
    main()
