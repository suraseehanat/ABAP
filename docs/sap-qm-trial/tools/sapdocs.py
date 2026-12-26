#!/usr/bin/env python3
"""Client for the public sap-docs MCP server (https://github.com/marianfoo/mcp-sap-docs).

  sapdocs.py search "query" [-k 10] [--ecc|--all]   SAP Help hits, default S/4HANA on-premise
  sapdocs.py fetch ID [--max 9000]                  full text of a hit
  sapdocs.py community "query" [-k 5]               SAP Community posts
  sapdocs.py object TYPE NAME                       release state / successor (TABL MARA, FUNC BAPI_..)
"""
import argparse, json, re, signal, sys, urllib.request
import saphelp
URL = "https://mcp-sap-docs.marianzeis.de/mcp"
sid, n = None, 0
signal.signal(signal.SIGPIPE, signal.SIG_DFL)   # quiet when piped into head

def rpc(method, params=None, notify=False):
    global sid, n
    n += 1
    msg = {"jsonrpc": "2.0", "method": method}
    if params is not None: msg["params"] = params
    if not notify: msg["id"] = n
    h = {"Content-Type": "application/json", "Accept": "application/json, text/event-stream", "User-Agent": "mcp-client/1.0", "MCP-Protocol-Version": "2025-06-18"}
    if sid: h["Mcp-Session-Id"] = sid
    with urllib.request.urlopen(urllib.request.Request(URL, json.dumps(msg).encode(), h), timeout=60) as r:
        sid = r.headers.get("Mcp-Session-Id") or sid
        t = r.read().decode()
    if notify or not t.strip(): return None
    if t.lstrip().startswith("{"): return json.loads(t)
    for l in t.splitlines():
        if l.startswith("data:") and json.loads(l[5:]).get("id") == msg["id"]: return json.loads(l[5:])

def call(tool, args):
    if not sid:   # a second initialize in one session is refused
        rpc("initialize", {"protocolVersion": "2025-06-18", "capabilities": {}, "clientInfo": {"name": "mcp-client", "version": "1.0"}})
        rpc("notifications/initialized", notify=True)
    r = rpc("tools/call", {"name": tool, "arguments": args})
    if "error" in r: sys.exit("ERROR " + json.dumps(r["error"]))
    return "\n".join(c.get("text", "") for c in r["result"]["content"])

clean = lambda s: re.sub(r"\s+", " ", re.sub(r"<[^>]+>|&hellip;", " ", s or "")).strip()
p = argparse.ArgumentParser(description=__doc__, formatter_class=argparse.RawDescriptionHelpFormatter)
p.add_argument("cmd", choices=["search", "fetch", "community", "object"]); p.add_argument("a"); p.add_argument("b", nargs="?")
p.add_argument("-k", type=int, default=10); p.add_argument("--max", type=int, default=9000); p.add_argument("--ecc", action="store_true"); p.add_argument("--all", action="store_true")
o = p.parse_args()
if o.cmd == "search":
    q = {"query": o.a, "k": o.k, "includeSamples": False}
    if not o.all: q["product"] = "SAP_ERP" if o.ecc else "SAP_S4HANA_ON-PREMISE"
    got = json.loads(call("search", q))
    if not got["results"]: sys.exit(got.get("error") or "nothing found")
    for r in got["results"]:
        if r["id"].startswith("sap-help") or o.all: print(f"{r['id']}\n  {r['title']} | {r['url'].split('?')[0].replace(' ', '%20')}\n  {clean(r['snippet'])[:260]}")
elif o.cmd == "fetch":
    d = json.loads(call("fetch", {"id": o.a}))
    if "title" not in d: sys.exit("NOT SERVED: " + str(d.get("error") or d)[:200] + "\nread it from the portal instead: saphelp.py page <the URL that search printed>")
    m = saphelp.parts(d["url"].split("?")[0])
    if m: saphelp.keep(m[0], m[2], d["title"], d["url"].split("?")[0], d["text"])
    if m and (m[0] == "SAP_S4HANA_ON-PREMISE") == o.ecc: print(f"NOTE: this is the {m[0]} copy, not the one you asked for. Read the exact page with saphelp.py page URL")
    print(d["title"], "|", d["url"].split("?")[0], "\n", d["text"][:o.max])
elif o.cmd == "community":
    for kudos in (1, 0):   # posts that someone liked first, any post when there are none
        got = json.loads(call("sap_community_search", {"query": o.a, "k": o.k, "minKudos": kudos}))
        if got["results"]: break
    else: sys.exit(got.get("error") or "no posts found")
    for r in got["results"][:o.k]: print(f"{r['id']}\n  {r['title']} | {r['url']}\n  {clean(r.get('snippet'))[:700]}")
else:
    print(call("sap_get_object_details", {"object_type": o.a.upper(), "object_name": o.b.upper(), "system_type": "private_cloud"})[:1800])
