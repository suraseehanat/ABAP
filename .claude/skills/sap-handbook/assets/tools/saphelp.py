#!/usr/bin/env python3
"""Read SAP Help Portal pages straight from help.sap.com. This is the reader to prefer: a URL names one
page of one product, while sapdocs.py fetch looks a page up by its number and may return the SAP ERP copy.

  saphelp.py page URL [URL ...]     text of one or more pages (URL as sapdocs.py search prints it)
  saphelp.py toc URL [regex]        table of contents of the guide a page belongs to, with the URL of every page
  saphelp.py guide URL [regex]      cache every page of that guide whose title matches, for grep

Every page read is kept in .build/help/<page>@<product>.txt (a private research cache: never commit or republish it).
check_facts.py compares the cited sources with that folder.
"""
import concurrent.futures as cf, html, json, os, re, sys, time, urllib.request
OUT = os.path.join(os.path.dirname(os.path.abspath(__file__)), ".build", "help"); os.makedirs(OUT, exist_ok=True)

def get(u):
    for i in range(3):
        try:
            with urllib.request.urlopen(urllib.request.Request("https://help.sap.com/http.svc/" + u, headers={"User-Agent": "Mozilla/5.0"}), timeout=20) as r: return json.load(r)["data"]
        except (OSError, ValueError, KeyError):
            if i == 2: raise
            time.sleep(1 + 2 * i)

def parts(url):
    m = re.search(r"/docs/([^/]+)/([0-9a-f]{32})/([^/?#]+?)(?:\.html)?(?:[?#].*)?$", url)
    if not m: sys.exit(f"need a page URL like https://help.sap.com/docs/SAP_S4HANA_ON-PREMISE/<guide>/<page>.html, got: {url}")
    return m.groups()

def deliverable(product, guide, topic):
    return get(f"deliverableMetadata?product_url={product}&topic_url={topic}.html&deliverable_url={guide}&version=LATEST&deliverableInfo=1&toc=1")["deliverable"]

def text(h):
    h = re.sub(r"(?s)<(script|style).*?</\1>", "", h); h = re.sub(r"</t[dh]>\s*<t[dh][^>]*>", " | ", h); h = re.sub(r"<(p|li|tr|h\d|div|br|dt|dd)[^>]*>", "\n", h)
    return re.sub(r"\n\s*\n+", "\n", html.unescape(re.sub(r"<[^>]+>", " ", h)).replace("\xa0", " ")).strip()

def cached(product, topic): return os.path.join(OUT, f"{topic}@{product}.txt")   # the ERP and the S/4HANA copy of a page share a number

def keep(product, topic, title, url, body):
    """remember a page that was read, so that a citation can be traced to it"""
    f = cached(product, topic); s = f"{title} | {url}\n{body}\n"
    open(f, "w", encoding="utf-8").write(s); return s

def pull(d, product, guide, topic, title=""):
    b = get(f"pagecontent?deliverable_id={d['id']}&buildNo={d['buildNo']}&file_path={topic}.html")
    return keep(product, topic, (b.get("currentPage") or {}).get("t") or title or topic, f"https://help.sap.com/docs/{product}/{guide}/{topic}.html", text(b.get("body", "")))

def toc(url):
    product, guide, topic = parts(url); d = deliverable(product, guide, topic)
    c = get(f"pagecontent?deliverable_id={d['id']}&buildNo={d['buildNo']}&file_path={topic}.html&deliverableInfo=1&toc=1")["deliverable"]; out = []
    def walk(ns, i):
        for n in ns:
            if n.get("u"): out.append((n["u"].split("#")[0].removesuffix(".html"), n["t"], i))
            walk(n.get("c") or [], i + 1)
    walk(c.get("fullToc") or [], 0)
    return product, guide, d, c.get("title") or guide, out

if __name__ == "__main__":
    if len(sys.argv) < 3 or sys.argv[1] not in ("page", "toc", "guide"): sys.exit(__doc__)
    cmd, pat = sys.argv[1], re.compile(sys.argv[3], re.I) if len(sys.argv) > 3 and sys.argv[1] != "page" else None
    if cmd == "page":
        bad = 0
        for u in sys.argv[2:]:
            p = parts(u); f = cached(p[0], p[2])
            try: print(open(f, encoding="utf-8").read() if os.path.exists(f) else pull(deliverable(*p), *p))
            except Exception as e: bad = 1; print(f"NOT READ: {u} ({e!r})"[:300])
        sys.exit(bad)
    product, guide, d, name, pages = toc(sys.argv[2])
    pages = [p for p in pages if not pat or pat.search(p[1])]; print(f"# {name}: {len(pages)} pages")
    if cmd == "toc":
        for u, t, i in pages: print(f"{'  ' * i}{t}  https://help.sap.com/docs/{product}/{guide}/{u}.html")
        sys.exit()
    todo, end, miss = [p for p in pages if not os.path.exists(cached(product, p[0]))], time.time() + float(os.environ.get("HELP_LIMIT", 60)), []
    def one(p):
        try:
            if time.time() > end: raise TimeoutError
            pull(d, product, guide, p[0], p[1])
        except Exception: miss.append(p[1])
    with cf.ThreadPoolExecutor(6) as ex: list(ex.map(one, todo))
    print(f"cached {len(pages) - len(miss)} of {len(pages)} in {OUT}" + (f"; {len(miss)} not read, run again (HELP_LIMIT={os.environ.get('HELP_LIMIT', 60)} seconds)" if miss else ""))
