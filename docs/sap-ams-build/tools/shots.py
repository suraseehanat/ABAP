#!/usr/bin/env python3
"""Takes the screen pictures of one chapter from the real app:  python3 shots.py 13 [part of a picture name]

Runs ams/shots/13.mjs, which opens AMS at a scene of the sample year and calls snap(page, 'approve').
The pictures land in content/shots/13-approve.png, smaller and with fewer colours so that the book stays light.
"""
import os, pathlib, subprocess, sys, tempfile
from PIL import Image
ROOT = pathlib.Path(__file__).resolve().parent.parent
no = sys.argv[1]
with tempfile.TemporaryDirectory() as raw:
    env = {**os.environ, "SHOTS": raw, **({"ONLY": sys.argv[2]} if len(sys.argv) > 2 else {})}
    done = subprocess.run(["node", f"shots/{no}.mjs"], cwd=ROOT / "ams", env=env)
    for p in sorted(pathlib.Path(raw).glob("*.png")):
        im = Image.open(p).convert("RGB")
        phone = im.width < 1300                       # a phone picture has 3 pixels per point, a PC picture 2
        k = 2 / 3 if phone else 0.8
        im = im.resize((round(im.width * k), round(im.height * k)), Image.LANCZOS)
        # the default method loses the green of one small word; kmeans brings the grey of the page back to its exact value
        im = im.quantize(256, method=Image.Quantize.MAXCOVERAGE, kmeans=2, dither=Image.Dither.NONE)
        im.save(ROOT / "content/shots" / f"{no}-{p.name}", optimize=True)
        print(f"content/shots/{no}-{p.name}", im.size)
sys.exit(done.returncode)
