#!/usr/bin/env python3
"""Check every `TABLE-FIELD`, message (`M3 351`) and other SAP code in `backticks` in content/*.md against the SAP repository data.
   check_facts.py [03 07 ...]    Exit 1 when something is contradicted, 2 when something could not be checked.
   Names that were reviewed by hand go into allow.txt (format: see allow() in sapds.py)."""
import concurrent.futures as cf, glob, os, re, sys
import saphelp, sapds
D = os.path.join(os.path.dirname(os.path.abspath(__file__)), "..", "content")
allow = sapds.allow()
def known(t):
    """what the repository calls this name: the title of the T-code, table, function module, program, structure or data element"""
    kinds = ("func", "tran", "tabl", "prog") if t.startswith(("BAPI_", "RFC_")) else ("tran", "tabl", "func", "prog", "dtel") if len(t) > 6 or "_" in t else ("tran", "tabl", "dtel")
    lost = None
    for k in kinds:   # the site answers 500 for some names it does not have: ask the other kinds before giving up
        x = sapds.tried(sapds.page, k, t)
        if isinstance(x, Exception): lost = x
        elif x[0]: return x[0]
    if lost: raise lost
    return None
files = [f for f in sorted(glob.glob(D + "/[0-9]*.md")) if not sys.argv[1:] or os.path.basename(f)[:2] in sys.argv[1:]]
fld, tc, ms = {}, {}, {}
for f in files:
    for n, l in enumerate(open(f, encoding="utf-8"), 1):
        w = f"{os.path.basename(f)}:{n}"
        for t, x in re.findall(r"`([A-Z][A-Z0-9_]{2,15})-([A-Z][A-Z0-9_]{1,15})`", l): fld.setdefault((t, x), []).append(w)
        # every other code in backticks: T-codes (QA32, F-28, S_ALR_87012357), tables, BAPIs. Nothing is left out silently.
        for t in re.findall(r"`(?:/n)?([A-Z][A-Z0-9_]{2,29}|[A-Z]{1,2}[-.][A-Z0-9]{1,3})`", l): tc.setdefault(t, []).append(w)
        for c, m, q, cell in re.findall(r"`([A-Z0-9+#][A-Z0-9+#_]{0,19}) (\d{3})`(?:\s*[\"“]([^\"”]+)[\"”]|\s+([^|`\n]+?)\s*\|)?", l): ms.setdefault((c, m), []).append((w, q or cell))   # any message class, text in quotes or in a table cell
bad, unk, soft = [], [], []
with cf.ThreadPoolExecutor(6) as ex:
    get = lambda f, ks: dict(zip(ks, ex.map(lambda k: sapds.tried(f, k), ks)))
    T, R, M = get(sapds.fields, sorted({t for t, _ in fld})), get(known, sorted(t for t in tc if t not in allow)), get(sapds.messages, sorted({c for c, _ in ms}))
lost = lambda d: [k for k, v in d.items() if isinstance(v, sapds.Unreachable)]
missed = [f"table {k}" for k in lost(T)] + [f"code {k}" for k in lost(R)] + [f"message class {k}" for k in lost(M)]
fld = {k: w for k, w in fld.items() if k[0] not in lost(T)}; tc = {k: w for k, w in tc.items() if k not in lost(R) and k not in allow}; ms = {k: w for k, w in ms.items() if k[0] not in lost(M)}
for (t, x), w in fld.items():
    if f"{t}-{x}" in allow or t in allow: continue
    if T[t] is None: unk.append(f"table {t} (-{x}) {w[0]}")
    elif x not in T[t]: bad.append(f"no field {t}-{x}: {', '.join(w[:3])}")
unk += [f"code {t} {w[0]}" for t, w in tc.items() if R[t] is None]
for (c, m), w in ms.items():
    if M[c] is None: unk.append(f"message class {c} {w[0][0]}"); continue
    if m not in M[c]: bad.append(f"no message {c} {m}: {w[0][0]}")
print(f"fields {len(fld)}  codes {len(tc)}  messages {len(ms)}")
for (c, m), w in sorted(ms.items()):
    if M[c] and m in M[c]: print(f"  msg {c} {m} = {M[c][m]}   <- {w[0][0]}")
norm = lambda s: re.sub(r"[^a-z&]+", " ", s.lower()).strip()
for (c, m), w in sorted(ms.items()):
    if not M[c] or m not in M[c]: continue
    parts = [norm(p) for p in re.split(r"&\d?", M[c][m])]
    for where, q in w:
        if q and re.search("[A-Za-z]{4}", q) and not all(p in norm(q) for p in parts if len(p) > 3): soft.append(f"{c} {m} {where}: book \"{q}\" / SAP \"{M[c][m]}\"")
print("MESSAGE TEXT DIFFERS (shortened on purpose, or wrong number?)"); [print("  " + b) for b in soft]
print("CONTRADICTED"); [print("  " + b) for b in bad]
print("NOT IN ECC REPOSITORY (typing error, S/4HANA-only or a sample value? put reviewed names in allow.txt)"); [print("  " + u) for u in unk]
print("NOT CHECKED (site unreachable, run again)"); [print("  " + m) for m in missed]
# a citation says "I read this page": list the ones this machine has no copy of, in the product the source names
src = {}
for f in glob.glob(D + "/sources/*.yaml"):
    for k, u in re.findall(r"^((?:help|sup)-[\w-]+):.*?(https://help\.sap\.com/[^\"'}\n]+)", open(f, encoding="utf-8").read(), re.M): src[k] = saphelp.parts(u.strip())
    for k, u in re.findall(r"^(abap-[\w-]+):.*?(https://help\.sap\.com/doc/abapdocu[^\"'}\n]+)", open(f, encoding="utf-8").read(), re.M):
        if saphelp.keyword(u.strip()): product, page = saphelp.keyword(u.strip()); src[k] = (product, "", page)
keys = sorted({k for f in files for k in re.findall(r"@((?:help|abap|sup)-[\w-]+)", open(f, encoding="utf-8").read())})
print("CITED BUT NOT OPENED HERE (open them with saphelp.py page, or drop the citation)"); print("  " + " ".join(k for k in keys if not src.get(k) or not os.path.exists(saphelp.cached(src[k][0], src[k][2]))))
sys.exit(1 if bad else 2 if missed else 0)
