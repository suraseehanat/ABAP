#!/usr/bin/env python3
"""Local research cache of SAP Help guides (not committed, not redistributed).
   helptoc.py DELIVERABLE/TOPIC ...   -> .build/help/<Guide>.txt : every page as '=== sap-help-<loio> | title | url' + text"""
import concurrent.futures as cf, html, json, os, re, sys, time, urllib.request
OUT = os.path.join(os.path.dirname(os.path.abspath(__file__)), ".build", "help"); os.makedirs(OUT, exist_ok=True)
B = "https://help.sap.com/http.svc/"
def get(u):
    for i in (0, 1):
        try: return json.load(urllib.request.urlopen(urllib.request.Request(B + u, headers={"User-Agent": "Mozilla/5.0"}), timeout=25))["data"]
        except Exception:
            if i: raise
            time.sleep(1)
def text(h):
    h = re.sub(r"(?s)<(script|style).*?</\1>", "", h); h = re.sub(r"</t[dh]>\s*<t[dh][^>]*>", " | ", h)
    h = re.sub(r"<(p|li|tr|h\d|div|br|dt|dd)[^>]*>", "\n", h); return re.sub(r"\n\s*\n+", "\n", html.unescape(re.sub(r"<[^>]+>", " ", h)).replace("\xa0", " ")).strip()
T0 = time.time()
for a in sys.argv[1:]:
    d, topic = a.split("/")
    try:
        m = get(f"deliverableMetadata?product_url=SAP_S4HANA_ON-PREMISE&topic_url={topic}.html&deliverable_url={d}&version=2025.002&deliverableInfo=1&toc=1")["deliverable"]
        c = get(f"pagecontent?deliverable_id={m['id']}&buildNo={m['buildNo']}&file_path={topic}.html&deliverableInfo=1&toc=1")["deliverable"]
    except Exception as e: print("FAIL", a, repr(e)[:90]); continue
    pages = []
    def walk(ns, i):
        for n in ns:
            if n.get("u"): pages.append((n["u"].split("#")[0], n["t"], i))
            walk(n.get("c") or [], i + 1)
    walk(c.get("fullToc") or [], 0)
    def pull(p):
        try: return p, text(get(f"pagecontent?deliverable_id={m['id']}&buildNo={m['buildNo']}&file_path={p[0]}").get("body", "")) if time.time() - T0 < float(os.environ.get("HELP_LIMIT", 60)) else None
        except Exception: return p, None
    name = re.sub(r"\W+", "_", c.get("title") or d) + "_" + d[:6]; miss = 0
    with cf.ThreadPoolExecutor(10) as ex, open(f"{OUT}/{name}.txt", "w") as f:
        f.write("TOC\n" + "\n".join("  " * i + t for _, t, i in pages) + "\n\n")
        for (u, t, i), x in ex.map(pull, pages):
            miss += x is None
            f.write(f"=== sap-help-{u.split('.')[0]} | {t} | https://help.sap.com/docs/SAP_S4HANA_ON-PREMISE/{d}/{u}\n{x or '(not cached: use sapdocs.py fetch)'}\n\n")
    print(f"{len(pages):5} pages, {miss} missing  {name}  {time.time() - T0:.0f}s", flush=True)
