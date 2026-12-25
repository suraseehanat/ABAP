#!/usr/bin/env python3
"""Write terms.json: SAP texts of every T-code, table and message named in content/*.md. build.js uses it for the index at the back.
   Run again after a chapter names something new; build.js --check lists messages that are missing."""
import concurrent.futures as cf, glob, json, os, re
import sapds
H = os.path.dirname(os.path.abspath(__file__))
codes = set()
for f in glob.glob(H + "/../content/[0-9]*.md"): codes |= set(re.findall(r"`(?:/n)?([A-Z0-9][A-Z0-9_#+ ]{1,29})`", open(f, encoding="utf-8").read()))
SKIP = {"RM01", "PR00", "PSTAT"}   # sample storage location, condition type and field name that are also T-codes or structures
for f in glob.glob(H + "/../content/[0-9]*.md"): codes |= set(re.findall(r"`(?:/n)?([A-Z]{1,2}[-.][A-Z0-9]{1,3})`", open(f, encoding="utf-8").read()))   # F-28, F.13, V.23, MC.9
out = {"tcode": {}, "table": {}, "msg": {}}
msgs = {c for c in codes if re.fullmatch(r"[A-Z0-9#+]{1,4} \d{3}", c)}; rest = sorted(c for c in codes - msgs if " " not in c)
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
    B = dict(zip(rest, ex.map(lambda c: None if T[c] and re.fullmatch(TC, c) and c != "MCH1" else title("tabl", c), rest)))   # a sure T-code needs no second look-up
for m in sorted(msgs):
    c, n = m.split()
    if M[c] and n in M[c]: out["msg"][m] = M[c][n]
inner = lambda t: (re.search(r"\((.*)\)\s*$", t) or re.search(r"()", t)).group(1)
for c in rest:
    if c.isdigit() or c in SKIP: continue
    if T[c] and (not B[c] or c in {"MCBC", "SCAL"} or re.fullmatch(TC, c) and c != "MCH1"): out["tcode"][c] = inner(T[c]) or c
    elif B[c]: out["table"][c] = inner(B[c]) or c
for l in open(H + "/allow.txt", encoding="utf-8"):
    k, _, note = l.partition("#"); k = k.strip()
    if k and k in codes: out["tcode"][k] = note.strip()
if "VOV4" in out["tcode"]: out["tcode"]["VOV4"] = "Assign Item Categories (T184)"   # the repository text is a copy of VOV5; the parameter names view V_T184
json.dump(out, open(H + "/terms.json", "w", encoding="utf-8"), ensure_ascii=False, indent=0, sort_keys=True)
print({k: len(v) for k, v in out.items()}, "not in the repository:", " ".join(c for c in rest if not T[c] and not B[c] and re.search(r"\d|_", c))[:1500])
if missed: print("NOT CHECKED (site unreachable, run again):", " ".join(sorted(missed)))
