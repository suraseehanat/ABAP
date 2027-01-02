#!/usr/bin/env python3
"""python3 make_tables.py: writes *.tabl.xml, the cut down tables of the simulation.
Name, type and length of every field of BSID, BSAD and KNA1 are those of the real table (SE11).
ZFIT_CM_LOG is a table of the sample company."""
import pathlib

LINE = ("UMSKS CHAR 1, UMSKZ CHAR 1, AUGDT DATS 8, AUGBL CHAR 10, ZUONR CHAR 18, GJAHR NUMC 4, BELNR CHAR 10, BUZEI NUMC 3",
        "BUDAT DATS 8, XBLNR CHAR 16, BLART CHAR 2, SHKZG CHAR 1, DMBTR CURR 13.2, SGTXT CHAR 50, REBZG CHAR 10, REBZJ NUMC 4, REBZZ NUMC 3")
TABLES = {   # name: (text, key fields, other fields)
    "BSID": ("Accounting: Secondary Index for Customers", "MANDT CLNT 3, BUKRS CHAR 4, KUNNR CHAR 10, " + LINE[0], LINE[1]),
    "BSAD": ("Accounting: Secondary Index for Customers (Cleared Items)", "MANDT CLNT 3, BUKRS CHAR 4, KUNNR CHAR 10, " + LINE[0], LINE[1]),
    "KNA1": ("General Data in Customer Master", "MANDT CLNT 3, KUNNR CHAR 10", "NAME1 CHAR 35"),
    "ZFIT_CM_LOG": ("Credit memo printed", "MANDT CLNT 3, BUKRS CHAR 4, BELNR CHAR 10, GJAHR NUMC 4, ERDAT DATS 8, ERZET TIMS 6", "ERNAM CHAR 12"),
}

def field(spec, key):
    name, kind, size = spec.split()
    length, _, decimals = size.partition(".")
    packed = kind in ("CURR", "QUAN")
    inner = "P" if packed else {"NUMC": "N", "DATS": "D", "TIMS": "T"}.get(kind, "C")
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
    folder = pathlib.Path(__file__).parent
    for table in TABLES:
        (folder / f"{table.lower()}.tabl.xml").write_text(xml(table), encoding="utf-8")
    print(len(TABLES), "tables in", folder)
