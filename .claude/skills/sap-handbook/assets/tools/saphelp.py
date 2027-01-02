#!/usr/bin/env python3
"""Read SAP Help Portal pages straight from help.sap.com. This is the reader to prefer: a URL names one
page of one product, while sapdocs.py fetch looks a page up by its number and may return the SAP ERP copy.

  saphelp.py search PRODUCT "words" ["more words"]   pages of one product, with their URL. PRODUCT as it stands in a URL:
                                    SAP_NETWEAVER_750 (ABAP Workbench, debugger, transport), SAP_S4HANA_ON-PREMISE, SAP_ERP
  saphelp.py page URL [URL ...]     text of one or more pages (URL as search prints it). Also takes the ABAP keyword
                                    documentation: https://help.sap.com/doc/abapdocu_750_index_htm/7.50/en-US/abapread_table.htm
  saphelp.py toc URL [regex]        table of contents of the guide a page belongs to, with the URL of every page
  saphelp.py guide URL [regex]      cache every page of that guide whose title matches, for grep

Every page read is kept in .build/help/<page>@<product>.txt (a private research cache: never commit or republish it).
check_facts.py compares the cited sources with that folder.
"""
import concurrent.futures as cf, html, json, os, re, signal, sys, time, urllib.parse, urllib.request
OUT = os.path.join(os.path.dirname(os.path.abspath(__file__)), ".build", "help"); os.makedirs(OUT, exist_ok=True)

def get(u):
    for i in range(3):
        try:
            with urllib.request.urlopen(urllib.request.Request("https://help.sap.com/http.svc/" + urllib.parse.quote(u, safe="/?&=%"), headers={"User-Agent": "Mozilla/5.0"}), timeout=20) as r: return json.load(r)["data"]
        except (OSError, ValueError, KeyError):
            if i == 2: raise
            time.sleep(1 + 2 * i)

def parts(url):
    """(product, guide, page) of a page URL, or None. Some ECC guides are served as plain files: /doc/<guide>/<release>/en-US/<page>.html"""
    url = urllib.parse.unquote(url)
    m = re.search(r"/docs/([^/]+)/([0-9a-f]{32}|[a-z][a-z0-9_-]*)/([^/?#]+?)(?:\.html)?(?:[?#].*)?$", url)
    if m: return m.groups()
    m = re.search(r"help\.sap\.com/doc/([0-9a-f]{32})/([^/]+)/[\w-]+/([^/?#]+?)\.html(?:[?#].*)?$", url)
    return ("doc-" + re.sub(r"\W+", "_", m[2]), m[1], m[3]) if m else None

def keyword(url):
    """(product, page) of a page of the ABAP keyword documentation, or None"""
    m = re.search(r"help\.sap\.com/doc/(abapdocu_\d+)_index_htm/[^/]+/[\w-]+/([\w-]+)\.htm$", url)
    return (m[1], m[2]) if m else None

def read_keyword(url):
    """a page that does not exist answers with the start page of the documentation"""
    product, page = keyword(url); f = cached(product, page)
    if os.path.exists(f): return open(f, encoding="utf-8").read()
    with urllib.request.urlopen(urllib.request.Request(url, headers={"User-Agent": "Mozilla/5.0"}), timeout=20) as r:
        if not r.geturl().endswith(f"/{page}.htm"): raise ValueError("no such page")
        h = r.read().decode("utf-8", "replace")
    h = re.sub(r"<pre[^>]*>", "\n", h); m = re.search(r"(?s)<title>(.*?)</title>", h)
    return keep(product, page, html.unescape(m[1]).strip() if m else page, url, text(h))

def search(product, words):
    q = dict(area="content", language="en-US", state="PRODUCTION", q=words, transtype="standard,html", product=product, to=14, advancedSearch=0, excludeNotSearchable=1)
    return [((r.get("title") or "(no title)").strip(), "https://help.sap.com" + r["url"].split("?")[0]) for r in get("elasticsearch?" + urllib.parse.urlencode(q)).get("results", []) if r.get("url")]

def need(url):
    if not (p := parts(url)): sys.exit(f"need a page URL like https://help.sap.com/docs/SAP_S4HANA_ON-PREMISE/<guide>/<page>.html, got: {url}")
    return p

def deliverable(product, guide, topic):
    return get(f"deliverableMetadata?product_url={product}&topic_url={topic}.html&deliverable_url={guide}&version=LATEST&deliverableInfo=1&toc=1")["deliverable"]

def text(h):
    h = re.sub(r"(?s)<(script|style|title).*?</\1>", "", h); h = re.sub(r"<img[^>]*navstep[^>]*>", " &gt; ", h); h = re.sub(r"</t[dh]>\s*<t[dh][^>]*>", " | ", h); h = re.sub(r"<(p|li|tr|h\d|div|br|dt|dd)[^>]*>", "\n", h)
    return re.sub(r"\n\s*\n+", "\n", html.unescape(re.sub(r"<[^>]+>", " ", h)).replace("\xa0", " ")).strip()

def cached(product, topic): return os.path.join(OUT, f"{topic}@{product}.txt")   # the ERP and the S/4HANA copy of a page share a number

def keep(product, topic, title, url, body):
    """remember a page that was read, so that a citation can be traced to it"""
    f = cached(product, topic); s = f"{title} | {url}\n{body}\n"
    open(f, "w", encoding="utf-8").write(s); return s

def pull(d, product, guide, topic, title=""):
    b = get(f"pagecontent?deliverable_id={d['id']}&buildNo={d['buildNo']}&file_path={topic}.html")
    return keep(product, topic, (b.get("currentPage") or {}).get("t") or title or topic, f"https://help.sap.com/docs/{product}/{guide}/{topic}.html", text(b.get("body", "")))

def plain(url):
    p = parts(url)
    with urllib.request.urlopen(urllib.request.Request(urllib.parse.quote(urllib.parse.unquote(url), safe=":/?&=#"), headers={"User-Agent": "Mozilla/5.0"}), timeout=20) as r: h = r.read().decode("utf-8", "replace")
    m = re.search(r"(?s)<title>(.*?)</title>", h); return keep(p[0], p[2], html.unescape(m[1]).split(" - SAP Doc")[0].strip() if m else p[2], url, text(h))

def doc_toc(url):
    """/doc/ pages: the canonical link of a page names the book it stands in, and treedata.htm of that book is its table of contents"""
    def raw(u):
        with urllib.request.urlopen(urllib.request.Request(urllib.parse.quote(urllib.parse.unquote(u), safe=":/?&=#"), headers={"User-Agent": "Mozilla/5.0"}), timeout=20) as r: return r.read().decode("utf-8", "replace")
    root, rel, page = re.search(r"/doc/([0-9a-f]{32})/([^/]+)/[\w-]+/([^/?#]+?)\.html", url).groups()
    m = re.search(rf"/doc/([0-9a-f]{{32}})/[^/]+/[\w-]+/{page}\.html", raw(url)); book = m[1] if m else root
    rows = re.findall(r'gMenu\.Add\(\w+,"(.*?)","(.*?)",(\d+),', raw(f"https://help.sap.com/doc/{book}/{rel}/en-US/treedata.htm"))
    if not rows: sys.exit("no table of contents found for this guide: read its pages with saphelp.py page")
    base = f"https://help.sap.com/doc/{root}/{rel}/en-US/"
    # an entry frameset.htm?<book> is a book of its own: give its first page to toc to go on from there
    return f"doc-{rel}", root, None, html.unescape(rows[0][0]), [(base + re.sub(r"^frameset\.htm\?", "", u).split("#")[0].removesuffix(".html"), html.unescape(t), int(l)) for t, u, l in rows]

def toc(url):
    product, guide, topic = need(url)
    if product.startswith("doc-"): return doc_toc(url)
    d = deliverable(product, guide, topic)
    c = get(f"pagecontent?deliverable_id={d['id']}&buildNo={d['buildNo']}&file_path={topic}.html&deliverableInfo=1&toc=1")["deliverable"]; out = []
    def walk(ns, i):
        for n in ns:
            if n.get("u"): out.append((n["u"].split("#")[0].removesuffix(".html"), n["t"], i))
            walk(n.get("c") or [], i + 1)
    walk(c.get("fullToc") or [], 0)
    return product, guide, d, c.get("title") or guide, out

if __name__ == "__main__":
    signal.signal(signal.SIGPIPE, signal.SIG_DFL)   # quiet when piped into head
    if len(sys.argv) < 3 or sys.argv[1] not in ("search", "page", "toc", "guide"): sys.exit(__doc__)
    if sys.argv[1] == "search":
        for words in sys.argv[3:]:
            print(f"# {words}")
            for t, u in search(sys.argv[2], words): print(f"  {t}  {u}")
        sys.exit()
    cmd, pat = sys.argv[1], re.compile(sys.argv[3], re.I) if len(sys.argv) > 3 and sys.argv[1] != "page" else None
    if cmd == "page":
        bad = 0
        for u in sys.argv[2:]:
            if keyword(u):
                try: print(read_keyword(u))
                except Exception as e: bad = 1; print(f"NOT READ: {u} ({e!r})"[:300])
                continue
            p = need(u); f = cached(p[0], p[2])
            try: print(open(f, encoding="utf-8").read() if os.path.exists(f) else plain(u) if p[0].startswith("doc-") else pull(deliverable(*p), *p))
            except Exception as e: bad = 1; print(f"NOT READ: {u} ({e!r})"[:300])
        sys.exit(bad)
    product, guide, d, name, pages = toc(sys.argv[2])
    pages = [p for p in pages if not pat or pat.search(p[1])]; print(f"# {name}: {len(pages)} pages")
    if cmd == "toc":
        for u, t, i in pages: print(f"{'  ' * i}{t}  {u if u.startswith('https:') else f'https://help.sap.com/docs/{product}/{guide}/{u}'}.html")
        sys.exit()
    if d is None: sys.exit("this guide is served as single files: read its pages with saphelp.py page")
    todo, end, miss = [p for p in pages if not os.path.exists(cached(product, p[0]))], time.time() + float(os.environ.get("HELP_LIMIT", 60)), []
    def one(p):
        try:
            if time.time() > end: raise TimeoutError
            pull(d, product, guide, p[0], p[1])
        except Exception: miss.append(p[1])
    with cf.ThreadPoolExecutor(6) as ex: list(ex.map(one, todo))
    print(f"cached {len(pages) - len(miss)} of {len(pages)} in {OUT}" + (f"; {len(miss)} not read, run again (HELP_LIMIT={os.environ.get('HELP_LIMIT', 60)} seconds): {'; '.join(miss[:20])}" if miss else ""))
