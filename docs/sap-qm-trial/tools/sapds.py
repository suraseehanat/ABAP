#!/usr/bin/env python3
"""Look up ABAP Dictionary facts on sapdatasheet.org (ECC-level repository), cached in .build/ds.

  sapds.py tabl MARC [regex]     fields of a table          sapds.py tran MM01        transaction text / program
  sapds.py msag M3 [regex]       messages of a class        sapds.py func BAPI_.. [regex]   function interface
  sapds.py dtel|doma|shlp|prog NAME [regex]
  sapds.py find REGEX CLASS [CLASS ...]             messages of several classes whose text matches
"""
import concurrent.futures as cf, html, os, re, signal, sys, time, urllib.error, urllib.parse, urllib.request
CACHE = os.path.join(os.path.dirname(os.path.abspath(__file__)), ".build", "ds"); os.makedirs(CACHE, exist_ok=True)
DOWN = False
class Unreachable(Exception): pass

def allow():
    """allow.txt: {NAME: (kind, note)}. One name a line, 'NAME [skip|table|tcode]  # note':
       skip = not an SAP code (a sample storage location, say); table / tcode = which one is meant when the name is both;
       no kind = a T-code confirmed in SAP documentation that the ECC repository does not list. The note is its text in the index."""
    out, f = {}, os.path.join(os.path.dirname(os.path.abspath(__file__)), "allow.txt")
    for l in open(f, encoding="utf-8") if os.path.exists(f) else []:
        k, _, note = l.partition("#"); k = k.split()
        if k: out[k[0]] = (k[1] if len(k) > 1 else "", note.strip())
    return out

def tried(f, *a):
    """f(*a), or the Unreachable error itself, so one lost page does not end a whole check"""
    try: return f(*a)
    except Unreachable as e: return e

def page(kind, name):
    f = os.path.join(CACHE, f"{kind}_{name.lower().replace('/', '#')}.html")
    if not os.path.exists(f):
        url = f"https://www.sapdatasheet.org/abap/{kind}/{urllib.parse.quote(name.lower(), safe='')}.html"
        global DOWN
        for i in range(3):   # a dropped connection is not "not found": try again, never cache it, and stop asking once the site is gone
            if DOWN: raise Unreachable(url)
            try:
                with urllib.request.urlopen(urllib.request.Request(url, headers={"User-Agent": "Mozilla/5.0"}), timeout=15) as r: b = r.read()
                break
            except urllib.error.HTTPError as e:
                if e.code == 404: b = b""; break
            except OSError: pass
            time.sleep(1 + 2 * i)
        else:
            DOWN = True; raise Unreachable(url)
        tmp = f"{f}.{os.getpid()}"; open(tmp, "wb").write(b); os.replace(tmp, f)
    x = open(f, encoding="utf-8", errors="replace").read()
    m = re.search(r"<title>(.*?)</title>", x, re.S); t = html.unescape(m.group(1)).split(" - SAP Datasheet")[0].strip() if m else ""
    return (None, []) if not t.startswith("SAP ABAP") else (t, [[re.sub(r"\s+", " ", html.unescape(re.sub(r"<[^>]+>", " ", c))).strip() for c in re.findall(r"<t[dh].*?</t[dh]>", tr, re.S)] for tr in re.findall(r"<tr.*?</tr>", x, re.S)])

def fields(tab):
    """{FIELD: (type, length, text)} or None when the table is not in the repository"""
    t, rows = page("tabl", tab)
    return None if t is None else {r[1]: (r[5], r[6], r[8]) for r in rows if len(r) >= 9 and r[0].isdigit()}

def messages(cls):
    t, rows = page("msag", cls)
    return None if t is None else {r[1]: r[2] for r in rows if len(r) >= 3 and r[0].isdigit()}

if __name__ == "__main__":
    signal.signal(signal.SIGPIPE, signal.SIG_DFL)   # quiet when piped into head
    if len(sys.argv) < 3 or sys.argv[1] == "find" and len(sys.argv) < 4: sys.exit(__doc__)
    if sys.argv[1] == "find":
        pat, cls = re.compile(sys.argv[2], re.I), [c.upper() for c in sys.argv[3:]]
        with cf.ThreadPoolExecutor(6) as ex: got = dict(zip(cls, ex.map(lambda c: tried(messages, c), cls)))
        for c, m in got.items():
            if m is None or isinstance(m, Unreachable): print(f"{c}: {'no such class' if m is None else 'NOT CHECKED, site unreachable'}")
            else: [print(f"{c} {n} {t}") for n, t in m.items() if pat.search(t)]
        sys.exit()
    title, rows = page(sys.argv[1], sys.argv[2]); pat = re.compile(sys.argv[3], re.I) if len(sys.argv) > 3 else None
    if title is None: sys.exit(f"NOT FOUND in sapdatasheet: {sys.argv[1]} {sys.argv[2]} (S/4HANA-only objects are not listed there)")
    print("#", title)
    for r in rows:
        l = " | ".join(r)
        if len(r) > 1 and any(r[1:]) and (not pat or pat.search(l)): print(l[:260])
