#!/usr/bin/env python3
"""Write terms.json: SAP texts of every T-code, table and message named in content/*.md. build.js uses it for the index at the back.
   Run again after a chapter names something new; build.js --check lists messages that are missing."""
import concurrent.futures as cf, glob, json, os, re
import sapds
H = os.path.dirname(os.path.abspath(__file__))
codes = set()
for f in glob.glob(H + "/../content/[0-9]*.md"): codes |= set(re.findall(r"`(?:/n)?([A-Z0-9][A-Z0-9_#+ ]{1,29})`", open(f, encoding="utf-8").read()))
ALLOW = sapds.allow()   # names reviewed by hand: skip, table, tcode, or an S/4HANA-only T-code
for f in glob.glob(H + "/../content/[0-9]*.md"): codes |= set(re.findall(r"`(?:/n)?([A-Z]{1,2}[-.][A-Z0-9]{1,3})`", open(f, encoding="utf-8").read()))   # F-28, F.13, V.23, MC.9
codes = {c for c in codes if ALLOW.get(c, ("",))[0] != "skip"}
out = {"tcode": {}, "table": {}, "msg": {}}
msgs = {c for c in codes if re.fullmatch(r"[A-Z0-9#+][A-Z0-9#+_]{0,19} \d{3}", c)}; rest = sorted(c for c in codes - msgs if " " not in c and not c.isdigit())
missed = set()
def title(kind, c):
    t = sapds.tried(lambda: sapds.page(kind, c)[0])
    if isinstance(t, Exception): missed.add(c); return None
    return t
TC = r"([A-Z]{2,4}\d{1,3}[A-Z]?N?|C\d{3})"   # a name that is a table too (MCHB, MEAN) is a table, unless it looks like a T-code
with cf.ThreadPoolExecutor(6) as ex:
    cls = sorted({m.split()[0] for m in msgs}); M = dict(zip(cls, ex.map(lambda c: sapds.tried(sapds.messages, c), cls)))
    missed |= {c for c in cls if isinstance(M[c], Exception)}; M = {c: None if c in missed else v for c, v in M.items()}
    T = dict(zip(rest, ex.map(lambda c: title("tran", c), rest)))
    B = dict(zip(rest, ex.map(lambda c: None if T[c] and re.fullmatch(TC, c) and ALLOW.get(c, ("",))[0] != "table" else title("tabl", c), rest)))   # a sure T-code needs no second look-up
missed -= {c for c in rest if T[c] or B[c]}   # one of the two pages answered with a title: the name is known
for m in sorted(msgs):
    c, n = m.split()
    if M[c] and n in M[c]: out["msg"][m] = M[c][n]
inner = lambda t: (re.search(r"\((.*)\)\s*$", t) or re.search(r"()", t)).group(1)
for c in rest:
    kind, note = ALLOW.get(c, ("", ""))
    if T[c] and kind != "table" and (not B[c] or kind == "tcode" or re.fullmatch(TC, c)): out["tcode"][c] = note or inner(T[c]) or c
    elif B[c]: out["table"][c] = note or inner(B[c]) or c
    elif c in ALLOW and c not in missed: out["table" if kind == "table" else "tcode"][c] = note or c
tmp = f"{H}/.terms.{os.getpid()}"   # several writers may run this at the same time: never leave half a file
with open(tmp, "w", encoding="utf-8") as f: json.dump(out, f, ensure_ascii=False, indent=0, sort_keys=True)
os.replace(tmp, H + "/terms.json")
print({k: len(v) for k, v in out.items()}, "not in the repository:", " ".join(c for c in rest if not T[c] and not B[c] and c not in ALLOW and re.search(r"\d|_", c))[:1500])
if missed: print("NOT CHECKED (site unreachable, run again):", " ".join(sorted(missed)))
