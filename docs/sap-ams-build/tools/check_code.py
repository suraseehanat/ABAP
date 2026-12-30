#!/usr/bin/env python3
"""Every code block that names a file of app/ or ams/ must stand in that file, line by line:  python3 check_code.py

    ```abap app/abap/src/zcl_ams_asset_reader.clas.abap

A line with only "..." (or a comment that ends in ...) stands for lines left out. Indentation may be cut for print.
"""
import pathlib, re, sys
ROOT = pathlib.Path(__file__).resolve().parent.parent
bad = n = 0
for md in sorted((ROOT / "content").glob("[0-9][0-9]-*.md")):
    for m in re.finditer(r"^```(\w+) +((?:app|ams)/\S+)\n(.*?)^```", md.read_text(encoding="utf-8"), re.M | re.S):
        n += 1
        line = md.read_text(encoding="utf-8")[:m.start()].count("\n") + 1
        src = [x.strip() for x in (ROOT / m[2]).read_text(encoding="utf-8").splitlines()]
        at = 0
        for part in re.split(r"^\s*\.\.\.\s*$", m[3], flags=re.M):
            want = [x.strip() for x in part.strip("\n").splitlines()]
            hit = next((i for i in range(at, len(src) - len(want) + 1) if src[i:i + len(want)] == want), None) if want else at
            if hit is None:
                bad += 1
                first = next((w for w in want if w and w not in src), want[0])
                print(f"{md.name}:{line}: not in {m[2]}: {first}")
                break
            at = hit + len(want)
print(f"{n} code blocks compared, {bad} differ")
sys.exit(bool(bad))
