#!/usr/bin/env python3
"""Start a new handbook folder from this skill, or refresh the tools of one.

  new_book.py docs/sap-sd-guide            tools + book.yaml, CANON.md, allow.txt to fill in
  new_book.py --tools docs/sap-sd-guide    replace only the tool scripts; content, CANON.md, allow.txt and terms.json stay

A folder that already has chapters is never overwritten without --tools.
"""
import os, re, shutil, signal, subprocess, sys
signal.signal(signal.SIGPIPE, signal.SIG_DFL)   # quiet when piped into head
HERE = os.path.join(os.path.dirname(os.path.abspath(__file__)), "..", "assets")
args = [a for a in sys.argv[1:] if a != "--tools"]
if len(args) != 1 or args[0].startswith("-"): sys.exit(__doc__)
dest, only = os.path.abspath(args[0]), "--tools" in sys.argv
content, tools = os.path.join(dest, "content"), os.path.join(dest, "tools")
if only and not os.path.isdir(content): sys.exit(f"no book in {dest}: run without --tools to start one")
if not only and (os.path.exists(content) or os.path.exists(tools)): sys.exit(f"{dest} already has a book. Edit it there, or use --tools to refresh its scripts.")
os.makedirs(tools, exist_ok=True)
for f in sorted(os.listdir(os.path.join(HERE, "tools"))):
    if os.path.isfile(os.path.join(HERE, "tools", f)): shutil.copyfile(os.path.join(HERE, "tools", f), os.path.join(tools, ".gitignore" if f == "gitignore" else f))
if not only:
    os.makedirs(os.path.join(content, "sources"))
    shutil.copyfile(os.path.join(HERE, "book", "book.yaml"), os.path.join(content, "book.yaml"))
    for f in ("CANON.md", "allow.txt"): shutil.copyfile(os.path.join(HERE, "book", f), os.path.join(tools, f))
    open(os.path.join(tools, "terms.json"), "w").write('{"msg": {}, "table": {}, "tcode": {}}\n')
    open(os.path.join(dest, ".gitignore"), "w").write("dist/\n")
print(("refreshed the tools in " if only else "new book in ") + dest)
if only:   # a book from before the skill: its scripts had these values built in for MM
    y, a = open(os.path.join(content, "book.yaml"), encoding="utf-8").read(), os.path.join(tools, "allow.txt")
    old = [k for k in ("menu", "system", "user", "hint") if not re.search(rf"^{k}:", y, re.M)]
    if old: print(f"  add to content/book.yaml, or the look of the screens changes: {', '.join(old)} (see assets/book/book.yaml in the skill)")
    if not re.search(r"^\S+ +(skip|table|tcode)\b", open(a, encoding="utf-8").read() if os.path.exists(a) else "", re.M): print("  allow.txt has no reviewed kinds yet: compare it with assets/book/allow.txt in the skill, then run make_terms.py and look at the diff of terms.json")

def ok(*cmd):
    try: return subprocess.run(cmd, capture_output=True, cwd=tools).returncode == 0
    except OSError: return False
need = [("node", ok("node", "-v"), "Node.js 18 or later"), ("npm packages", os.path.isdir(os.path.join(tools, "node_modules")), f"cd {os.path.relpath(tools)} && npm ci"),
        ("playwright", ok("node", "-e", "require('playwright')"), "npm i --no-save playwright && npx playwright install chromium (for the PDF and the layout check)"),
        ("pypdf", ok(sys.executable, "-c", "import pypdf"), "pip install pypdf (page numbers in the PDF)"),
        ("numpy, pillow, pdftoppm", ok(sys.executable, "-c", "import numpy, PIL") and shutil.which("pdftoppm"), "pip install numpy pillow, and poppler-utils (floats.py only)")]
for name, there, how in need: print(f"  {'ok     ' if there else 'missing'} {name}{'' if there else ': ' + how}")
