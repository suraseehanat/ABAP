#!/usr/bin/env python3
"""python3 make_bapi.py: writes ddic/, the SAP objects that the write service needs in the simulation.
Structures and messages are cut down, but every name, type, length and text is that of the real object (SE11, SE91).
The two tables ZAMS_SIM_* exist only here: they stand for the locks of SM12 and for the screen layout."""
import pathlib, sys

sys.dont_write_bytecode = True              # the transpiler reads every file in this folder and stops at a .pyc
sys.path.insert(0, str(pathlib.Path(__file__).parent.parent))
import make_tables

STRUCTURES = {
    "BAPI1022_1": "COMP_CODE CHAR 4, ASSETMAINO CHAR 12, ASSETSUBNO CHAR 4",
    "BAPI1022_FEGLG001": "ASSETCLASS CHAR 8, DESCRIPT CHAR 50, SERIAL_NO CHAR 18, INVENT_NO CHAR 25",
    "BAPI1022_FEGLG003": "FROM_DATE DATS 8, TO_DATE DATS 8, COSTCENTER CHAR 10, PLANT CHAR 4, LOCATION CHAR 10, "
                         "ROOM CHAR 8, PERSON_NO NUMC 8, SHUTDOWN CHAR 1",
    "BAPI1022_FEGLG011": "DATE DATS 8, NOTE CHAR 15, INCLUDE_IN_LIST CHAR 1",
    "BAPITA": "WAIT CHAR 1",
}
KEY = "BUKRS CHAR 4, ANLN1 CHAR 12, ANLN2 CHAR 4"
TABLES = {
    "T093B": ("Company code-related depreciation area specifications", "MANDT CLNT 3, BUKRS CHAR 4, AFABE NUMC 2",
              "ABGJA NUMC 4"),
    "ZAMS_SIM_LOCK": ("Simulation: who has an asset open", KEY, "GUNAME CHAR 12"),
    "ZAMS_SIM_CLOSED": ("Simulation: fields closed by the screen layout", "ANLKL CHAR 8, FIELDNAME CHAR 30", "LAYOUT CHAR 4"),
}
DATA_ELEMENTS = {                             # those of the table ZAMS_MESSAGE and of the structures ZAMS_S_* in abap/src
    "BUKRS": "CHAR 4", "ANLN1": "CHAR 12", "ANLN2": "CHAR 4", "SYDATUM": "DATS 8", "SYUZEIT": "TIMS 6", "ADATU": "DATS 8",
    "BDATU": "DATS 8", "DEAKT": "DATS 8", "DZUGDAT": "DATS 8", "AFABG": "DATS 8", "IVDAT_ANLA": "DATS 8", "BUDAT": "DATS 8",
    "DATAB": "DATS 8", "DATBI": "DATS 8", "ANLKL": "CHAR 8", "TXA50_ANLT": "CHAR 50", "INVNR_ANLA": "CHAR 25",
    "AM_SERNR": "CHAR 18", "INVZU_ANLA": "CHAR 15", "ANEQS": "NUMC 1", "KOSTL": "CHAR 10", "KOKRS": "CHAR 4", "KTEXT": "CHAR 20",
    "WERKS_D": "CHAR 4", "NAME1": "CHAR 30", "STORT": "CHAR 10", "TEXT40": "CHAR 40", "RAUMNR": "CHAR 8", "PERNR_D": "NUMC 8",
    "AFASL": "CHAR 4", "NDJAR": "NUMC 3", "NDPER": "NUMC 3", "AFABE_D": "NUMC 2", "GJAHR": "NUMC 4", "POPER": "NUMC 3",
    "KANSW": "CURR 13.2", "WAERS": "CUKY 5",
}
MESSAGES = {
    "00": {"058": "Entry &1 &2 &3 does not exist in &4 (check entry)"},
    "AA": {"001": "Asset &1 &2 not in company code &3", "003": "Asset &1 &2 &3 is being processed by user &4",
           "048": "Authorization missing for &1 &2 &3 &4"},
    "AIST": {"001": "According to screen layout &4, field &1 of asset &2 &3 cannot be changed"},
    "AY": {"257": "Interval in closed fiscal year: editing not possible"},
    "BAPI1022": {"008": "Asset &1, subnumber &2 was changed"},
}

def tags(values, indent):
    return "".join(f"{' ' * indent}<{t}>{v}</{t}>\n" for t, v in values.items())

def file(name, kind, body):
    (folder / f"{name.lower()}.{kind.lower()}.xml").write_text(
        f'<?xml version="1.0" encoding="utf-8"?>\n<abapGit version="v1.0.0" serializer="LCL_OBJECT_{kind}" '
        'serializer_version="v1.0.0">\n <asx:abap xmlns:asx="http://www.sap.com/abapxml" version="1.0">\n  <asx:values>\n'
        + body + "  </asx:values>\n </asx:abap>\n</abapGit>\n", encoding="utf-8")

def structure(name, fields):
    head = {"TABNAME": name, "DDLANGUAGE": "E", "TABCLASS": "INTTAB", "DDTEXT": "Simulation of an SAP object"}
    file(name, "TABL", "   <DD02V>\n" + tags(head, 4) + "   </DD02V>\n   <DD03P_TABLE>\n"
         + "".join(make_tables.field(f, False) for f in fields.split(", ")) + "   </DD03P_TABLE>\n")

def message_class(name, texts):
    rows = "".join("    <T100>\n" + tags({"SPRSL": "E", "ARBGB": name, "MSGNR": number, "TEXT": text.replace("&", "&amp;")}, 5)
                   + "    </T100>\n" for number, text in texts.items())
    head = {"ARBGB": name, "MASTERLANG": "E", "STEXT": "Simulation of an SAP object"}
    file(name, "MSAG", "   <T100A>\n" + tags(head, 4) + "   </T100A>\n   <T100>\n" + rows + "   </T100>\n")

folder = pathlib.Path(__file__).parent / "ddic"
folder.mkdir(exist_ok=True)
for name, fields in STRUCTURES.items():
    structure(name, fields)
    if name.startswith("BAPI1022_FEGLG"):         # beside each group of values there is a group of marks with the same names
        structure(name + "X", ", ".join(f"{f.split()[0]} CHAR 1" for f in fields.split(", ")))
make_tables.TABLES.update(TABLES)
for name in TABLES:
    (folder / f"{name.lower()}.tabl.xml").write_text(make_tables.xml(name), encoding="utf-8")
for name, kind in DATA_ELEMENTS.items():
    datatype, length = kind.split()
    length, _, decimals = length.partition(".")
    values = {"ROLLNAME": name, "DDLANGUAGE": "E", "DDTEXT": name, "DTELMASTER": "E", "DATATYPE": datatype,
              "LENG": f"{int(length):06}", **({"DECIMALS": f"{int(decimals):06}"} if decimals else {})}
    file(name, "DTEL", "   <DD04V>\n" + tags(values, 4) + "   </DD04V>\n")
for name, texts in MESSAGES.items():
    message_class(name, texts)
print(len(list(folder.iterdir())), "objects in", folder)
