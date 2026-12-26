#!/usr/bin/env python3
"""floats.py OUTDIR [rounds]: find figures that leave a white gap on paper and let them move behind the next 1 to 4 blocks (print only).
   Tries one change per chapter and round, keeps it when the chapter gets fewer gaps, and writes floats.json for build.js. Run again after larger edits.
   A figure never passes a paragraph that points back at it (จอนี้, รูปนี้, ข้างบน, ด้านบน): reword that paragraph if the gap matters."""
import concurrent.futures as cf, glob, json, os, re, subprocess, sys, tempfile
import numpy as np
from PIL import Image
if len(sys.argv) < 2: sys.exit(__doc__)
if os.path.basename(os.path.abspath(sys.argv[1])) == "dist": sys.exit("OUTDIR gets draft files: use a temporary folder, not dist")
H = os.path.dirname(os.path.abspath(__file__)); OUT, ROUNDS = os.path.abspath(sys.argv[1]), int(sys.argv[2]) if len(sys.argv) > 2 else 12
KEEP = os.path.join(H, "floats.json"); os.makedirs(OUT, exist_ok=True); TRY = os.path.join(OUT, "floats-try.json")
def fill(pdf, n):
    def part(r):
        out = {}
        with tempfile.TemporaryDirectory() as t:
            subprocess.run(["pdftoppm", "-r", "40", "-gray", "-f", str(r[0]), "-l", str(r[1]), pdf, t + "/p"], check=True)
            for f in glob.glob(t + "/p*"):
                im = np.asarray(Image.open(f)); h = im.shape[0]; b = im[int(h * 20 / 297) - 2:int(h * 278 / 297) + 1]; rows = np.where((b < 200).any(axis=1))[0]
                out[int(re.search(r"(\d+)\.pgm", f).group(1))] = rows.max() / b.shape[0] if len(rows) else 0
        return out
    s = -(-n // 8)
    with cf.ThreadPoolExecutor(8) as ex: return {k: v for d in ex.map(part, [(i, min(i + s - 1, n)) for i in range(1, n + 1, s)]) for k, v in d.items()}
def measure(fl):
    json.dump(fl, open(TRY, "w")); o = subprocess.run(["node", "build.js", "--draft", "--floats", TRY, "--out", OUT], cwd=H, capture_output=True, text=True).stdout
    done = json.loads(re.search(r"floats (\{.*\})", o).group(1)); pdf = glob.glob(OUT + "/*.pdf")[0]
    T = subprocess.run(["pdftotext", "-layout", pdf, "-"], capture_output=True, text=True).stdout.split("\f")[:-1]; F = fill(pdf, len(T))
    ch = {}
    for p, t in enumerate(T, 1):
        m = re.search(r"(?:บทที|ภาคผนวก)\S*\s+([0-9A-F]+)\s", ([l for l in t.split("\n") if l.strip()] or [""])[-1])
        if m: ch.setdefault(m.group(1), []).append(p)
    score, gaps = {}, {}
    for c, ps in ch.items():
        score[c] = sum(max(0, .8 - F[p]) ** 2 for p in ps[:-1]) + len(ps) * .02
        gaps[c] = [m.group(1) for p in ps[:-1] if F[p] < .66 for m in [re.search(r"รูป\S{0,3}\s*([0-9A-F]+-\d+)", T[p])] if m]
    return done, score, gaps, len(T)
best = json.load(open(KEEP)) if os.path.exists(KEEP) else {}
done, score, gaps, n = measure(best); best = done; tried = set(); print("start", n, "pages", round(sum(score.values()), 2), flush=True)
for r in range(ROUNDS):
    t = dict(best); ch = {}
    for c, fs in gaps.items():
        for f in fs:
            k = next((k for k in range(best.get(f, 0) + 1, 5) if (f, k) not in tried), None)
            if k: t[f] = k; ch[c] = (f, k); tried.add((f, k)); break
    if not ch: break
    order = sorted(t, key=lambda f: (f.split("-")[0], int(f.split("-")[1]))); d2, s2, g2, n2 = measure({f: t[f] for f in order}); win = []
    for c, (f, k) in ch.items():
        if d2.get(f, 0) == k and s2.get(c, 9) < score[c] - .01: best[f] = k; score[c] = s2[c]; gaps[c] = g2[c]; win.append(f"{f}:{k}")
    json.dump({f: best[f] for f in sorted(best, key=lambda f: (f.split("-")[0].zfill(2), int(f.split("-")[1])))}, open(KEEP, "w"), indent=0); print(r + 1, "tried", len(ch), "kept", " ".join(win) or "none", "score", round(sum(score.values()), 2), flush=True)
