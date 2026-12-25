#!/usr/bin/env python3
"""Check every `TABLE-FIELD`, `T-code` and message (M3 351) in content/*.md against the SAP repository data.
   check_facts.py [03 07 ...]    Exit 1 when something is contradicted. allow.txt lists reviewed S/4HANA-only names."""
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
        for c, m, q in re.findall(r"\b(M[0-9A-Z]|MM|ME|CK|FF|F5|KI|VL|V1|AU)[ -]?(\d{3})\b(?:[^\"“`\n]{0,6}[\"“`]([^\"”`]+)[\"”`])?", l): ms.setdefault((c, m), []).append((w, q))
bad, unk = [], []
with cf.ThreadPoolExecutor(12) as ex:
    T = dict(zip({t for t, _ in fld}, ex.map(sapds.fields, {t for t, _ in fld}))); TT = list(tc); R = dict(zip(TT, ex.map(lambda t: sapds.page("tran", t)[0], TT))); C = list({c for c, _ in ms}); M = dict(zip(C, ex.map(sapds.messages, C)))
for (t, x), w in fld.items():
    if f"{t}-{x}" in allow or t in allow: continue
    if T[t] is None: unk.append(f"table {t} (-{x}) {w[0]}")
    elif x not in T[t]: bad.append(f"no field {t}-{x}: {', '.join(w[:3])}")
unk += [f"t-code {t} {w[0]}" for t, w in tc.items() if R[t] is None and t not in allow]
for (c, m), w in ms.items():
    if M[c] is None: continue
    if m not in M[c]: bad.append(f"no message {c} {m}: {w[0][0]}")
print(f"fields {len(fld)}  t-codes {len(tc)}  messages {len(ms)}")
for (c, m), w in sorted(ms.items()):
    if M[c] and m in M[c]: print(f"  msg {c} {m} = {M[c][m]}   <- {w[0][0]}")
print("CONTRADICTED"); [print("  " + b) for b in bad]
print("NOT IN ECC REPOSITORY (confirm as S/4HANA-only, then add to allow.txt)"); [print("  " + u) for u in unk]
sys.exit(1 if bad else 0)
