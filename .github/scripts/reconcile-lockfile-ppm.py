#!/usr/bin/env python3
"""Reconcile renv.lock Repository records against the dated PPM index.

The snapshot's own record resolution can consult surfaces beyond the
PPM-enforcement guards (observed on run 46306188637: PMCMRplus recorded
at CRAN's 1.9.13 while the dated index served 1.9.12, failing the PPM
restorability check). This step makes the lockfile's Repository-source
records match the dated index exactly — the same surface the render CI
restores from — with formatting-preserving text edits so the weekly diff
stays minimal.

Usage: reconcile-lockfile-ppm.py <renv.lock> <index.csv> <ppm-url>

index.csv: two columns (pkg, version) produced from available.packages()
on the dated URL in the same run.
"""
import json
import sys

def main():
    lock_path, index_path, ppm_url = sys.argv[1], sys.argv[2], sys.argv[3]

    idx = {}
    with open(index_path, newline="") as fh:
        for row in csv_rows(fh):
            idx[row[0]] = row[1]

    with open(lock_path, encoding="utf-8") as fh:
        lines = fh.read().split("\n")

    # ── 1. rewrite R.Repositories PPM URLs to the dated snapshot ──
    # Whole-URL replacement keeps the __linux__/<distro> form so the
    # render's restore keeps getting PPM BINARIES instead of falling back
    # to source builds on the plain /cran/<date> URL.
    import re
    repos_changed = 0
    for i, line in enumerate(lines):
        if '"URL"' in line and "packagemanager.posit.co" in line:
            new_line = re.sub(
                r'"URL": "https://packagemanager\.posit\.co/cran[^"]*"',
                '"URL": "{}"'.format(ppm_url),
                line,
            )
            if new_line != line:
                lines[i] = new_line
                repos_changed += 1

    # ── 2. reconcile Repository-source (non-Bioc) record versions ──
    ver_changed = []
    i = 0
    pkg_re = None
    import re
    while i < len(lines):
        line = lines[i]
        m = re.match(r'^    "([^"]+)": \{$', line)
        if m:
            pkg = m.group(1)
            # 找该记录块的范围(到下一个同层键或 R 块结束)
            j = i + 1
            block_end = None
            while j < len(lines):
                l = lines[j]
                if re.match(r'^    \},?$', l):      # 记录结束(最后一条无逗号)
                    block_end = j
                    break
                if re.match(r'^    "[^"]+": \{$', l):  # 下一条记录
                    block_end = j
                    break
                j += 1
            if block_end is None:
                i += 1
                continue
            block = lines[i:block_end]
            text_block = "\n".join(block)
            if ('"Source": "Repository"' in text_block
                    and "bioconductor" not in text_block.lower()
                    and pkg in idx):
                vm = re.search(r'^      "Version": "([^"]+)",?$', text_block, re.M)
                if vm and vm.group(1) != idx[pkg]:
                    new_v = idx[pkg]
                    fixed = re.sub(
                        r'^      "Version": "[^"]+",?$',
                        '      "Version": "{}",'.format(new_v),
                        text_block,
                        count=1,
                        flags=re.M,
                    )
                    lines[i:block_end] = fixed.split("\n")
                    ver_changed.append((pkg, vm.group(1), new_v))
            i = block_end
        else:
            i += 1

    with open(lock_path, "w", encoding="utf-8") as fh:
        fh.write("\n".join(lines))

    # ── 3. validate ──
    with open(lock_path, encoding="utf-8") as fh:
        lk = json.load(fh)
    for pkg, old_v, new_v in ver_changed:
        got = lk["Packages"][pkg]["Version"]
        assert got == new_v, f"{pkg}: reconcile 未生效 ({got})"
    detail = "; ".join(f"{p} {o} -> {n}" for p, o, n in ver_changed)
    print(f"reconciled: {repos_changed} repo URL(s) pinned to {ppm_url}; "
          f"{len(ver_changed)} version(s) aligned to the dated index"
          + (": " + detail if ver_changed else ""))

def csv_rows(fh):
    import csv
    reader = csv.reader(fh)
    header = next(reader)
    # write.table 输出: "pkg" "version" 两列(带引号)
    pi = header.index("pkg") if "pkg" in header else 0
    vi = header.index("version") if "version" in header else 1
    for row in reader:
        if len(row) >= 2:
            yield (row[pi].strip('"'), row[vi].strip('"'))

if __name__ == "__main__":
    main()
