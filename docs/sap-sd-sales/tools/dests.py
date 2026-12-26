"""Print {named destination: page number} for a PDF, so the table of contents can carry page numbers."""
import json, sys
from pypdf import PdfReader
r = PdfReader(sys.argv[1])
pages = {p.indirect_reference.idnum: i + 1 for i, p in enumerate(r.pages)}
out = {}
for name, d in r.named_destinations.items():
    ref = d.get("/Page")
    n = pages.get(getattr(ref, "idnum", None))
    if n:
        out[name.lstrip("/")] = n
print(json.dumps(out))
