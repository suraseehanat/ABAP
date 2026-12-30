#!/usr/bin/env python3
"""python3 make_tables.py: writes tables/*.tabl.xml, the cut down SAP tables of the simulation.
Name, type and length of every field are those of the real table (SE11), except ACDOCA: its names come from the SAP
documentation, its types and lengths are not verified. Compare them in SE11 before you build on them.
To simulate one more table, add it below and run this again."""
import pathlib

KEY = "MANDT CLNT 3, BUKRS CHAR 4, ANLN1 CHAR 12, ANLN2 CHAR 4"
AMOUNTS = """KANSW ANSWL ANSAZ KNAFA NAFAP NAFAV NAFAL ZUSNA
             KSAFA SAFAP SAFAV SAFAL ZUSSA KAAFA AAFAP AAFAV AAFAL ZUSAA"""
TABLES = {   # name: (text, key fields, other fields)
    "ANLA": ("Asset Master Record Segment", KEY,
             "ANLKL CHAR 8, KTOGR CHAR 8, ZUGDT DATS 8, DEAKT DATS 8, ANEQS NUMC 1, AIBN1 CHAR 12, AIBN2 CHAR 4, "
             "MEINS UNIT 3, MENGE QUAN 13.3, INKEN CHAR 1, IVDAT DATS 8, INVZU CHAR 15, INVNR CHAR 25, "
             "TXT50 CHAR 50, SERNR CHAR 18"),
    "ANLZ": ("Time-Dependent Asset Allocations", KEY + ", BDATU DATS 8",
             "ADATU DATS 8, KOSTL CHAR 10, WERKS CHAR 4, STORT CHAR 10, RAUMN CHAR 8, PERNR NUMC 8"),
    "ANLB": ("Depreciation terms", KEY + ", AFABE NUMC 2, BDATU DATS 8",
             "ADATU DATS 8, AFABG DATS 8, AFASL CHAR 4, NDJAR NUMC 3, NDPER NUMC 3, XAFBE CHAR 1"),
    "ANLC": ("Asset Value Fields", KEY + ", GJAHR NUMC 4, AFABE NUMC 2",
             ", ".join(f"{f} CURR 13.2" for f in AMOUNTS.split())),
    "ACDOCA": ("Universal Journal Entry Line Items",
               "RCLNT CLNT 3, RLDNR CHAR 2, RBUKRS CHAR 4, GJAHR NUMC 4, BELNR CHAR 10, DOCLN CHAR 6",
               "RACCT CHAR 10, HSL CURR 23.2, RHCUR CUKY 5, POPER NUMC 3, BUDAT DATS 8, "
               "ANLN1 CHAR 12, ANLN2 CHAR 4, AFABE NUMC 2, SLALITTYPE CHAR 5"),
    "T001": ("Company Codes", "MANDT CLNT 3, BUKRS CHAR 4", "WAERS CUKY 5, KTOPL CHAR 4"),
    "T001W": ("Plants/Branches", "MANDT CLNT 3, WERKS CHAR 4", "NAME1 CHAR 30, BWKEY CHAR 4"),
    "T001K": ("Valuation area", "MANDT CLNT 3, BWKEY CHAR 4", "BUKRS CHAR 4"),
    "T499S": ("Location", "MANDT CLNT 3, WERKS CHAR 4, STAND CHAR 10", "KTEXT CHAR 40"),
    "CSKS": ("Cost Center Master Data", "MANDT CLNT 3, KOKRS CHAR 4, KOSTL CHAR 10, DATBI DATS 8", "DATAB DATS 8, BUKRS CHAR 4"),
    "CSKT": ("Cost Center Texts", "MANDT CLNT 3, SPRAS LANG 1, KOKRS CHAR 4, KOSTL CHAR 10, DATBI DATS 8", "KTEXT CHAR 20"),
    "T095": ("Balance sheet accounts for depreciation areas", "MANDT CLNT 3, KTOPL CHAR 4, KTOGR CHAR 8, AFABE NUMC 2",
             "KTANSW CHAR 10, KTANZA CHAR 10"),
    "T095B": ("G/L accounts value adjustment", "MANDT CLNT 3, KTOPL CHAR 4, KTOGR CHAR 8, AFABE NUMC 2",
              "KTNAFB CHAR 10, KTNAFG CHAR 10, KTSAFB CHAR 10, KTAAFB CHAR 10, KTAAFG CHAR 10"),
}

def field(spec, key):
    name, kind, size = spec.split()
    length, _, decimals = size.partition(".")
    packed = kind in ("CURR", "QUAN")
    inner = "P" if packed else {"NUMC": "N", "DATS": "D"}.get(kind, "C")
    size_in_memory = int(length) // 2 + 1 if packed else int(length) * 2
    tags = [("FIELDNAME", name), *([("KEYFLAG", "X")] if key else []), ("ADMINFIELD", "0"),
            ("INTTYPE", inner), ("INTLEN", f"{size_in_memory:06}"), ("DATATYPE", kind), ("LENG", f"{int(length):06}"),
            *([("DECIMALS", f"{int(decimals):06}")] if decimals else [])]
    return "    <DD03P>\n" + "".join(f"     <{t}>{v}</{t}>\n" for t, v in tags) + "    </DD03P>\n"

def xml(table):
    text, keys, others = TABLES[table]
    head = {"TABNAME": table, "DDLANGUAGE": "E", "TABCLASS": "TRANSP", "CLIDEP": "X", "DDTEXT": text, "CONTFLAG": "A"}
    return ('<?xml version="1.0" encoding="utf-8"?>\n'
            '<abapGit version="v1.0.0" serializer="LCL_OBJECT_TABL" serializer_version="v1.0.0">\n'
            ' <asx:abap xmlns:asx="http://www.sap.com/abapxml" version="1.0">\n  <asx:values>\n   <DD02V>\n'
            + "".join(f"    <{t}>{v}</{t}>\n" for t, v in head.items()) + "   </DD02V>\n   <DD03P_TABLE>\n"
            + "".join(field(f, True) for f in keys.split(", ")) + "".join(field(f, False) for f in others.split(", "))
            + "   </DD03P_TABLE>\n  </asx:values>\n </asx:abap>\n</abapGit>\n")

if __name__ == "__main__":
    folder = pathlib.Path(__file__).parent / "tables"
    folder.mkdir(exist_ok=True)
    for table in TABLES:
        (folder / f"{table.lower()}.tabl.xml").write_text(xml(table), encoding="utf-8")
    print(len(TABLES), "tables in", folder)
