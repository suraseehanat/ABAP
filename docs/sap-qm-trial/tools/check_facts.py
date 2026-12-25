#!/usr/bin/env python3
"""Check every `TABLE-FIELD`, `T-code` and message (M3 351) in content/*.md against the SAP repository data.
   check_facts.py [03 07 ...]    Exit 1 when something is contradicted, 2 when something could not be checked. allow.txt lists reviewed S/4HANA-only names."""
import concurrent.futures as cf, glob, os, re, sys
import sapds
D = os.path.join(os.path.dirname(os.path.abspath(__file__)), "..", "content")
allow = {l.split("#")[0].strip() for l in open(os.path.join(os.path.dirname(os.path.abspath(__file__)), "allow.txt"))} if os.path.exists(os.path.join(os.path.dirname(os.path.abspath(__file__)), "allow.txt")) else set()
files = [f for f in sorted(glob.glob(D + "/[0-9]*.md")) if not sys.argv[1:] or os.path.basename(f)[:2] in sys.argv[1:]]
fld, tc, ms = {}, {}, {}
for f in files:
    for n, l in enumerate(open(f, encoding="utf-8"), 1):
        w = f"{os.path.basename(f)}:{n}"
        for t, x in re.findall(r"`([A-Z][A-Z0-9_]{2,15})-([A-Z][A-Z0-9_]{1,15})`", l): fld.setdefault((t, x), []).append(w)
        for t in re.findall(r"`([A-Z]{2,4}\d{1,3}[A-Z]?N?|MM[A-Z]{2}|OM[A-Z0-9]{2}|OB[A-Z0-9]{2}|SPRO|MASS|SARA|MIGO|MIRO|MIR\d|LSMW|LTMC|LTMOM|CKMLCP|CKM3N?)`", l): tc.setdefault(t, []).append(w)
        for c, m, q, cell in re.findall(r"`([A-Z0-9+#]{1,4}) (\d{3})`(?:\s*[\"“]([^\"”]+)[\"”]|\s+([^|`\n]+?)\s*\|)?", l): ms.setdefault((c, m), []).append((w, q or cell))   # any message class, text in quotes or in a table cell
bad, unk, soft = [], [], []
with cf.ThreadPoolExecutor(6) as ex:
    get = lambda f, ks: dict(zip(ks, ex.map(lambda k: sapds.tried(f, k), ks)))
    T, R, M = get(sapds.fields, sorted({t for t, _ in fld})), get(lambda t: sapds.page("tran", t)[0], sorted(tc)), get(sapds.messages, sorted({c for c, _ in ms}))
lost = lambda d: [k for k, v in d.items() if isinstance(v, sapds.Unreachable)]
missed = [f"table {k}" for k in lost(T)] + [f"t-code {k}" for k in lost(R)] + [f"message class {k}" for k in lost(M)]
fld = {k: w for k, w in fld.items() if k[0] not in lost(T)}; tc = {k: w for k, w in tc.items() if k not in lost(R)}; ms = {k: w for k, w in ms.items() if k[0] not in lost(M)}
for (t, x), w in fld.items():
    if f"{t}-{x}" in allow or t in allow: continue
    if T[t] is None: unk.append(f"table {t} (-{x}) {w[0]}")
    elif x not in T[t]: bad.append(f"no field {t}-{x}: {', '.join(w[:3])}")
unk += [f"t-code {t} {w[0]}" for t, w in tc.items() if R[t] is None and t not in allow and not sapds.tried(lambda: sapds.page('tabl', t)[0])]
for (c, m), w in ms.items():
    if M[c] is None: unk.append(f"message class {c} {w[0][0]}"); continue
    if m not in M[c]: bad.append(f"no message {c} {m}: {w[0][0]}")
print(f"fields {len(fld)}  t-codes {len(tc)}  messages {len(ms)}")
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
print("NOT IN ECC REPOSITORY (confirm as S/4HANA-only, then add to allow.txt)"); [print("  " + u) for u in unk]
print("NOT CHECKED (site unreachable, run again)"); [print("  " + m) for m in missed]
sys.exit(1 if bad else 2 if missed else 0)
