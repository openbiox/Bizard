#!/usr/bin/env python3
"""Regression test for scripts/compress-images.sh.

Builds synthetic fixtures covering every input class the optimizer must
distinguish (truecolor RGB/RGBA PNG, indexed PNG, grayscale PNG, JPEG with
EXIF orientation + ICC profile, and a JPEG mislabelled with a .png
extension), runs the script twice, and asserts:

  * no file ever grows and dimensions never change;
  * lossless-only inputs stay pixel-identical (raw decoded bytes);
  * one-time pngquant inputs become indexed, keep hard alpha, and stay
    within a 35 dB PSNR floor for visible pixels;
  * JPEG optimization keeps decoded pixels, EXIF orientation and ICC;
  * the second run is a byte-for-byte no-op (idempotence);
  * a malformed short PNG is reported as an error without aborting.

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

from PIL import Image, ImageDraw

ROOT = Path(__file__).resolve().parent.parent
SCRIPT = ROOT / "scripts" / "compress-images.sh"
WIDTH, HEIGHT = 320, 240
COLORS = [
    (230, 25, 75), (60, 180, 75), (255, 225, 25), (0, 130, 200),
    (245, 130, 48), (145, 30, 180), (70, 240, 240), (240, 50, 230),
    (0, 128, 128), (128, 0, 0), (0, 0, 128), (128, 128, 0),
    (255, 128, 0), (128, 0, 128), (0, 255, 127), (75, 0, 130),
]
ICC_PROFILE = b"BizardTestICCProfile!" * 8


def sha256(path):
    return hashlib.sha256(path.read_bytes()).hexdigest()


def rgb_bytes(image):
    return image.convert("RGB").tobytes()


def rgba_bytes(image):
    return image.convert("RGBA").tobytes()


def alpha_bytes(image):
    return image.convert("RGBA").getchannel("A").tobytes()


def make_fixtures(directory):
    rgb = Image.new("RGB", (WIDTH, HEIGHT))
    pixels = rgb.load()
    for y in range(HEIGHT):
        for x in range(WIDTH):
            pixels[x, y] = COLORS[((x // 10) + (y // 10) * 3) % len(COLORS)]
    rgb.save(directory / "truecolor_rgb.png")

    rgba = rgb.convert("RGBA")
    mask = Image.new("L", (WIDTH, HEIGHT), 0)
    ImageDraw.Draw(mask).ellipse((80, 40, 240, 200), fill=255)
    rgba.putalpha(mask)
    rgba.save(directory / "truecolor_rgba.png")

    rgb.quantize(colors=64).save(directory / "indexed_64.png")
    rgb.convert("L").save(directory / "gray.png")

    exif = rgb.getexif()
    exif[0x0112] = 6
    rgb.save(
        directory / "photo.jpg",
        format="JPEG",
        quality=98,
        subsampling=0,
        exif=exif.tobytes(),
        icc_profile=ICC_PROFILE,
    )
    rgb.save(directory / "mislabeled_jpeg.png", format="JPEG", quality=95)


def pixel_psnr(before, after, skip_transparent=False):
    before_rgba = before.convert("RGBA")
    after_rgba = after.convert("RGBA")
    sse = 0
    count = 0
    for p0, p1 in zip(before_rgba.getdata(), after_rgba.getdata()):
        if skip_transparent and p0[3] == 0:
            continue
        for channel in range(3):
            delta = p0[channel] - p1[channel]
            sse += delta * delta
        count += 3
    if sse == 0 or count == 0:
        return math.inf
    return 10 * math.log10(255 ** 2 / (sse / count))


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

        assert "PNG one-time pngquant applied: 2" in run1.stdout, run1.stdout
        assert "errors: 0" in run1.stdout, run1.stdout
        assert "errors: 0" in run2.stdout, run2.stdout
        assert "Files optimized (strictly smaller): 0" in run2.stdout, run2.stdout
        assert "Files optimized (strictly smaller): 0" not in run1.stdout, run1.stdout

        for name in names:
            before_path, after_path = originals / name, work / name
            assert after_path.stat().st_size <= before_sizes[name], f"{name} grew"
            assert after1_hashes[name] == after2_hashes[name], f"{name} changed on second run"
            assert after1_hashes[name] != before_hashes[name], f"{name} was not optimized"

            before = Image.open(before_path)
            before.load()
            after = Image.open(after_path)
            after.load()
            assert before.size == after.size, f"{name} dimensions changed"

            if name in ("photo.jpg", "mislabeled_jpeg.png", "gray.png"):
                assert rgb_bytes(before) == rgb_bytes(after), f"{name} lossless path changed pixels"
            elif name == "indexed_64.png":
                assert before.mode == after.mode == "P"
                assert rgba_bytes(before) == rgba_bytes(after), "indexed PNG changed pixels"
                assert len(set(before.convert("RGBA").getdata())) == len(
                    set(after.convert("RGBA").getdata())
                ), "indexed PNG changed used colour count"
            elif name == "truecolor_rgb.png":
                assert after.mode == "P", "truecolor PNG was not quantized to a palette"
                assert after_path.stat().st_size < before_sizes[name]
                assert pixel_psnr(before, after) >= 35.0, "RGB quality below 35 dB"
            elif name == "truecolor_rgba.png":
                assert after.mode == "P", "truecolor RGBA PNG was not quantized to a palette"
                assert after_path.stat().st_size < before_sizes[name]
                assert alpha_bytes(before) == alpha_bytes(after), "binary alpha changed"
                assert pixel_psnr(before, after, skip_transparent=True) >= 35.0, "RGBA quality < 35 dB"

            print(f"ok  {name:<24} {before_sizes[name]:>7} -> {after_path.stat().st_size:>7} bytes")

        photo_before = Image.open(originals / "photo.jpg")
        photo_after = Image.open(work / "photo.jpg")
        photo_before.load()
        photo_after.load()
        assert photo_before.getexif().get(0x0112) == 6
        assert photo_after.getexif().get(0x0112) == 6, "EXIF orientation was stripped"
        assert photo_before.info.get("icc_profile") == ICC_PROFILE
        assert photo_after.info.get("icc_profile") == ICC_PROFILE, "ICC profile was stripped"
        assert (work / "mislabeled_jpeg.png").read_bytes()[:2] == b"\xff\xd8"
        print("ok  photo.jpg metadata preserved (EXIF orientation 6, ICC profile intact)")

        malformed = tmp / "malformed"
        malformed.mkdir()
        (malformed / "sig_only.png").write_bytes(b"\x89PNG\r\n\x1a\n")
        bad = subprocess.run(["bash", str(SCRIPT), str(malformed)], capture_output=True, text=True)
        assert bad.returncode != 0, "malformed PNG should make the run exit non-zero"
        assert "optipng error" in bad.stderr, bad.stderr
        assert "errors: 1" in bad.stdout, bad.stdout
        print("ok  malformed 8-byte PNG reported as optipng error without aborting")

        print("compress-images.sh: all assertions passed (idempotent, lossless-safe, smaller-only)")


if __name__ == "__main__":
    main()
