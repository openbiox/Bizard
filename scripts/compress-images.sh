#!/usr/bin/env bash
# compress-images.sh — Idempotent, near-lossless image optimization for Bizard
#
# Design invariants (see also .github/workflows/compress-images.yml):
#   1. Lossy palette quantization (pngquant) runs ONLY on truecolor PNGs
#      (IHDR color type 2 = RGB, 6 = RGBA). pngquant writes an indexed PNG
#      (color type 3); later runs skip lossy quantization for it and only
#      apply lossless optipng, so a palette is never shrunk twice. This
#      one-time pass is lossy by design (within PNG_QUALITY); semi-
#      transparent alpha may also be quantized.
#   2. JPEG optimization is lossless and metadata-preserving: jpegoptim
#      runs without --max / --strip-*, so decoded pixels stay bit-identical,
#      EXIF orientation and ICC profiles survive, and one pass converges.
#   3. A file is replaced only when the final result is strictly smaller;
#      otherwise the original bytes are restored. PNG dimensions are
#      verified unchanged and optipng failures restore the original.
#   4. Running the script twice is a no-op: the second pass changes nothing.
#   5. Files are classified by magic bytes, not by extension.
#
# Usage:
#   bash scripts/compress-images.sh [directory]
#
# Environment:
#   PNG_QUALITY   pngquant quality range for the one-time lossy pass
#                 (default: 80-95)

set -euo pipefail

DIR="${1:-images}"
PNG_QUALITY="${PNG_QUALITY:-80-95}"

missing=()
for tool in pngquant optipng jpegoptim; do
    command -v "$tool" >/dev/null 2>&1 || missing+=("$tool")
done
if [ "${#missing[@]}" -gt 0 ]; then
    echo "ERROR: missing required tools: ${missing[*]}" >&2
    exit 127
fi
if [ ! -d "$DIR" ]; then
    echo "ERROR: directory not found: $DIR" >&2
    exit 1
fi

WORK_DIR=$(mktemp -d "${TMPDIR:-/tmp}/bizard-compress.XXXXXX")
trap 'rm -rf "$WORK_DIR"' EXIT

file_size() {
    stat -c%s "$1" 2>/dev/null || stat -f%z "$1"
}

file_kind() {
    local hex
    hex=$(od -An -tx1 -N8 "$1" | tr -d ' \n')
    case "$hex" in
        89504e470d0a1a0a*) echo png ;;
        ffd8*) echo jpeg ;;
        *) echo other ;;
    esac
}

png_colortype() {
    if [ "$(file_size "$1")" -lt 26 ]; then
        return 0
    fi
    od -An -tu1 -j25 -N1 "$1" | tr -d ' '
}

human_size() {
    awk -v b="$1" 'BEGIN {
        if (b >= 1048576) printf "%.2f MiB", b / 1048576;
        else if (b >= 1024) printf "%.1f KiB", b / 1024;
        else printf "%d B", b
    }'
}

echo "=== Bizard Image Compression ==="
echo "Directory: $DIR"
echo ""

png_seen=0
png_quantized=0
png_indexed_skipped=0
png_other_lossless=0
jpeg_seen=0
other_seen=0
optimized=0
unchanged=0
failed=0
total_before=0
total_after=0

process_png() {
    local file="$1"
    local before after ctype backup candidate rc
    before=$(file_size "$file")
    ctype=$(png_colortype "$file")
    backup="$WORK_DIR/orig.bin"
    cp -p "$file" "$backup"

    if [ "$ctype" = "2" ] || [ "$ctype" = "6" ]; then
        candidate="$WORK_DIR/quantized.png"
        rm -f "$candidate"
        rc=0
        pngquant --quality="$PNG_QUALITY" --speed 1 --output "$candidate" -- "$file" >/dev/null 2>&1 || rc=$?
        if [ "$rc" -eq 0 ] && [ -s "$candidate" ] && [ "$(file_size "$candidate")" -lt "$before" ]; then
            cp "$candidate" "$file"
            png_quantized=$((png_quantized + 1))
        elif [ "$rc" -ne 0 ] && [ "$rc" -ne 98 ] && [ "$rc" -ne 99 ]; then
            echo "  ! pngquant error (exit $rc), keeping original: $file" >&2
            failed=$((failed + 1))
        fi
    elif [ "$ctype" = "3" ]; then
        png_indexed_skipped=$((png_indexed_skipped + 1))
    else
        png_other_lossless=$((png_other_lossless + 1))
    fi

    local opti_rc=0
    optipng -quiet -o2 "$file" >/dev/null 2>&1 || opti_rc=$?

    if [ "$opti_rc" -ne 0 ]; then
        cp -p "$backup" "$file"
        echo "  ! optipng error (exit $opti_rc), restored original: $file" >&2
        failed=$((failed + 1))
        after=$before
    elif ! cmp -s <(head -c 24 "$backup") <(head -c 24 "$file"); then
        cp -p "$backup" "$file"
        echo "  ! PNG dimensions changed, restored original: $file" >&2
        failed=$((failed + 1))
        after=$before
    else
        after=$(file_size "$file")
    fi

    if [ "$after" -gt "$before" ] || { [ "$after" -eq "$before" ] && ! cmp -s "$backup" "$file"; }; then
        cp -p "$backup" "$file"
        after=$before
    fi

    if [ "$after" -lt "$before" ]; then
        echo "  ✓ $file: $(human_size "$before") → $(human_size "$after") (-$(( (before - after) * 100 / before ))%)"
        optimized=$((optimized + 1))
    else
        unchanged=$((unchanged + 1))
    fi
    total_before=$((total_before + before))
    total_after=$((total_after + after))
}

process_jpeg() {
    local file="$1"
    local before after backup rc
    before=$(file_size "$file")
    backup="$WORK_DIR/orig.bin"
    cp -p "$file" "$backup"

    rc=0
    jpegoptim --quiet "$file" >/dev/null 2>&1 || rc=$?
    if [ "$rc" -ne 0 ]; then
        cp -p "$backup" "$file"
        echo "  ! jpegoptim error (exit $rc), keeping original: $file" >&2
        failed=$((failed + 1))
        after=$before
    else
        after=$(file_size "$file")
        if [ "$after" -gt "$before" ] || { [ "$after" -eq "$before" ] && ! cmp -s "$backup" "$file"; }; then
            cp -p "$backup" "$file"
            after=$before
        fi
    fi

    if [ "$after" -lt "$before" ]; then
        echo "  ✓ $file: $(human_size "$before") → $(human_size "$after") (-$(( (before - after) * 100 / before ))%)"
        optimized=$((optimized + 1))
    else
        unchanged=$((unchanged + 1))
    fi
    total_before=$((total_before + before))
    total_after=$((total_after + after))
}

while IFS= read -r -d '' file; do
    case "$(file_kind "$file")" in
        png)
            png_seen=$((png_seen + 1))
            process_png "$file"
            ;;
        jpeg)
            jpeg_seen=$((jpeg_seen + 1))
            process_jpeg "$file"
            ;;
        *)
            other_seen=$((other_seen + 1))
            ;;
    esac
done < <(find "$DIR" -type f -print0)

echo ""
echo "=== Compression Summary ==="
echo "Files scanned: PNG $png_seen, JPEG $jpeg_seen, other (untouched) $other_seen"
echo "PNG one-time pngquant applied: $png_quantized | indexed PNGs kept lossless-only: $png_indexed_skipped | other non-RGB kept lossless-only: $png_other_lossless"
echo "Files optimized (strictly smaller): $optimized | unchanged: $unchanged | errors: $failed"
if [ "$total_before" -gt 0 ]; then
    saved=$((total_before - total_after))
    echo "Total PNG+JPEG: $(human_size "$total_before") → $(human_size "$total_after") (saved $(human_size "$saved"), -$(( saved * 100 / total_before ))%)"
fi
if [ "$failed" -gt 0 ]; then
    echo "ERROR: $failed file(s) hit tool errors; see messages above." >&2
    exit 1
fi
