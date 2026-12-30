#!/usr/bin/env python3
"""python3 make_company.py: writes company.json, what the sample company has in SAP from 2026 to January 2028,
each row with the day it appears. The amounts come from register.py of the asset accounting handbook, nobody types them."""
import datetime as dt, json, pathlib, sys
sys.dont_write_bytecode = True
from make_tables import TABLES
HERE = pathlib.Path(__file__).parent
sys.path.insert(0, str(HERE / "../../../../sap-aa-guide/tools"))
from register import A as REGISTER, M as month, state

FOREVER, FIRST_DAY, OPEN = "99991231", "19000101", "20270101"
# asset class: useful life in years, account determination, end of its accounts
# (1610x00 costs, 1690x00 accumulated depreciation, 5310x00 expense)
CLASS = {
    1100: (20, "00010000", "0200"), 2000: (5, "00020000", "0100"), 3100: (5, "00031000", "0300"),
    3200: (3, "00032000", "0400"), 4000: (0, "00040000", "0500"), 5000: (3, "00050000", "0600")}
DOWN_PAYMENT, IMPAIRMENT, IMPAIRMENT_COST = "1180200", "1695100", "5320100"
OTHER_SIDE, EARLIER_YEARS = "1999100", "4910200"

# asset: first posting, day the record appears, tag, serial number,
# plant, location, room, holder, cost center (None: as in register.py)
MASTER = {
    "110001-0": ("20170101", OPEN, "TC-BD-0001", "", "1000", "", "", "", None),
    "200005-0": ("20230105", OPEN, "TC-MC-0005", "MG-2212-114", "1000", "WELD", "W-01", "", None),
    "200006-0": ("20230703", OPEN, "TC-MC-0006", "DP-2306-020", "1000", "PRESS", "P-01", "", None),
    "200007-0": ("20250401", OPEN, "TC-MC-0007", "HP60-2503-007", "1000", "PRESS", "P-01", "", None),
    "200008-0": ("20250106", OPEN, "TC-MC-0008", "SH30-2412-033", "1000", "PRESS", "P-02", "", None),
    "200009-0": ("20240108", OPEN, "TC-MC-0009", "PB100-2312-009", "1000", "PRESS", "P-02", "", None),
    "200012-0": ("20261209", OPEN, "TC-MC-0012", "SW35-2611-078", "1000", "WELD", "W-01", "", None),
    "200012-1": ("20270310", "20270310", "TC-MC-0013", "", "1000", "WELD", "W-02", "", None),
    "200013-0": ("20270120", "20270105", "TC-MC-0014", "", "1000", "WELD", "W-01", "", None),
    "200014-0": ("20270225", "20270225", "TC-MC-0015", "", "1100", "WH01", "", "", None),
    "200015-0": ("20270110", "20270110", "TC-IT-0017", "UP10-2612-417", "1000", "OFFICE", "B-201", "", 1040),
    "200020-0": ("20270615", "20270615", "TC-MC-0020", "", "1000", "PAINT", "PT-01", "", None),
    "200021-0": ("20270615", "20270615", "TC-MC-0021", "", "1000", "PAINT", "PT-01", "", None),
    "310004-0": ("20270105", "20270105", "TC-VH-0004", "", "1000", "OFFICE", "", "", None),
    "310005-0": ("20250110", OPEN, "TC-VH-0005", "FL25-2412-501", "1000", "PRESS", "", "", None),
    "320011-0": ("20230601", OPEN, "TC-IT-0011", "NB14-2305-311", "1000", "OFFICE", "B-201", "", None),
    "320015-0": ("20260701", OPEN, "TC-IT-0015", "NB14-2606-815", "1000", "OFFICE", "B-201", "10000061", None),
    "320017-0": ("20270120", "20270120", "TC-IT-0017", "UP10-2612-417", "1000", "OFFICE", "B-201", "", 0),   # no cost center yet
    "400005-0": ("20270305", "20270210", "", "", "1000", "PAINT", "", "", 1010),
    "500003-0": ("20260101", OPEN, "", "", "1000", "OFFICE", "B-201", "", None),
}
OUTSIDE_REGISTER = {"200015-0": (2000, "UPS 10 kVA"), "400005-0": (4000, "Powder coating line")}   # both lose their value
ORIGINAL = {"320017-0": "200015-0", "200020-0": "400005-0", "200021-0": "400005-0"}
LINE = {"1": 1000000, "2": 500000}          # the two invoices of the coating line
ADVANCE, UPS = 300000, 108000

def main():
    codes()
    for asset in MASTER: master(asset)
    later_changes()
    for asset in REGISTER: plans(asset)
    plans_outside_register()
    openings()
    documents()
    runs()
    CHANGES.sort(key=lambda c: c["day"])       # stable: rows of one day keep their order
    text = json.dumps({t: [f.split()[0].lower() for f in fields(t)] for t in TABLES})
    lines = ",\n".join(json.dumps(c, ensure_ascii=False) for c in CHANGES)
    (HERE / "company.json").write_text(f'{{"columns": {text},\n"changes": [\n{lines}\n]}}\n', encoding="utf-8")
    print(len(CHANGES), "changes in company.json")

# ---------- rows ----------
CHANGES = []
fields = lambda table: (TABLES[table][1] + ", " + TABLES[table][2]).split(", ")
def initial(field):
    """What ABAP keeps in an empty field. The client stays empty too: ABAP of the simulation writes it that way."""
    _, kind, size = field.split()
    return {"NUMC": "0" * int(size.partition(".")[0]), "DATS": "00000000", "CURR": 0, "QUAN": 0}.get(kind, "")
def put(day, table, **values):
    unknown = set(values) - {f.split()[0].lower() for f in fields(table)}
    assert not unknown, (table, unknown)
    row = [values.get(f.split()[0].lower(), initial(f)) for f in fields(table)]
    CHANGES.append({"day": day, "table": table, "row": [amount(v) for v in row]})
def change(day, asset, since=None, **values):
    """The accountant changes a record in AS02. Dated fields get a new interval, unless since names an old one."""
    CHANGES.append({"day": day, "asset": asset, "from": since or day, "fields": values})
def amount(v): return v if isinstance(v, str) else int(v) if v == int(v) else float(v)
def key(asset):
    number, sub = asset.split("-")
    return {"anln1": number.zfill(12), "anln2": sub.zfill(4)}
account = lambda number: str(number).zfill(10)
def of(asset): return REGISTER[asset][:2] if asset in REGISTER else OUTSIDE_REGISTER[asset]
def costs(asset): return "161" + CLASS[of(asset)[0]][2]
def depreciation(asset): return "169" + CLASS[of(asset)[0]][2]
def expense(asset): return "531" + CLASS[of(asset)[0]][2]
def day_of(m, d=1): return f"{m // 12}{m % 12 + 1:02}{d:02}"
def last_day(m): return (dt.date((m + 1) // 12, (m + 1) % 12 + 1, 1) - dt.timedelta(1)).strftime("%Y%m%d")

# ---------- codes and accounts ----------
def codes():
    put(OPEN, "T001", bukrs="1000", waers="THB", ktopl="TC01")
    for plant, name in ("1000", "Rayong Plant"), ("1100", "Bangna DC"):
        put(OPEN, "T001W", werks=plant, name1=name, bwkey=plant)
        put(OPEN, "T001K", bwkey=plant, bukrs="1000")
    for plant, code, name in (("1000", "WELD", "Welding area"), ("1000", "PRESS", "Press shop"),
                              ("1000", "PAINT", "Painting area"), ("1000", "OFFICE", "Office building"),
                              ("1100", "WH01", "Warehouse Bangna")):
        put(OPEN, "T499S", werks=plant, stand=code, ktext=name)
    for number, english, thai in (("1010", "Production", "ฝ่ายผลิต"), ("1020", "Maintenance", "ฝ่ายซ่อมบำรุง"),
                                  ("1030", "Warehouse Bangna", "คลังบางนา"), ("1040", "Office", "สำนักงาน")):
        same = {"kokrs": "1000", "kostl": number.zfill(10), "datbi": FOREVER}
        put(OPEN, "CSKS", **same, datab="20170101", bukrs="1000")
        for language, name in ("E", english), ("2", thai): put(OPEN, "CSKT", **same, spras=language, ktext=name)
    for years, group, end in CLASS.values():
        same = {"ktopl": "TC01", "ktogr": group, "afabe": "01"}
        put(OPEN, "T095", **same, ktansw=account("161" + end), ktanza=account(DOWN_PAYMENT))
        if years:                                # the coating line under construction has no depreciation accounts
            put(OPEN, "T095B", **same, ktnafb=account("169" + end), ktnafg=account("531" + end),
                ktaafb=account(IMPAIRMENT), ktaafg=account(IMPAIRMENT_COST))

# ---------- asset master records ----------
def master(asset):
    first, appears, tag, serial, plant, location, room, holder, cost_center = MASTER[asset]
    number, text = of(asset)
    if cost_center is None: cost_center = REGISTER[asset][2]
    origin = key(ORIGINAL[asset]) if asset in ORIGINAL else {"anln1": "", "anln2": ""}
    put(appears, "ANLA", bukrs="1000", **key(asset), anlkl=str(number).zfill(8), ktogr=CLASS[number][1], txt50=text, invnr=tag,
        sernr=serial, zugdt=first if first <= appears else "00000000", aibn1=origin["anln1"], aibn2=origin["anln2"],
        meins="PC", menge=50 if asset == "500003-0" else 1, inken="" if number == 1100 else "X")
    if first > appears: change(first, asset, first_acq_date=first)
    put(appears, "ANLZ", bukrs="1000", **key(asset), adatu=FIRST_DAY, bdatu=FOREVER, werks=plant, stort=location, raumn=room,
        kostl=str(cost_center).zfill(10) if cost_center else "", pernr=holder or "00000000")
    years = CLASS[number][0]
    start = day_of(month(REGISTER[asset][3][0][0])) if asset in REGISTER else "00000000" if number == 4000 else "20270101"
    for area, dep_key in ("01", "LINS"), ("15", "TH04" if asset == "310004-0" else "TH02"):
        put(appears, "ANLB", bukrs="1000", **key(asset), afabe=area, adatu=FIRST_DAY, bdatu=FOREVER, afabg=start,
            afasl=dep_key if years else "0000", ndjar=f"{5 if area == '15' and years == 3 else years:03}")
    if asset in RETIRED: change(RETIRED[asset], asset, deactivation_date=RETIRED[asset])

def later_changes():
    change("20270201", "320017-0", since=FIRST_DAY, cost_center="0000001040")
    change("20270401", "310005-0", cost_center="0000001030", plant="1100", location="WH01", room="")
    change("20271130", "500003-0", quantity=45)

RETIRED = {"200005-0": "20270630", "200006-0": "20270831", "320011-0": "20270831", "200015-0": "20270120", "400005-0": "20270615"}

# ---------- plan values up to the end of the year (ANLC, area 01) ----------
EVENTS = {"200008-0": "20270215", "200009-0": "20271231", "500003-0": "20271130", **RETIRED}   # days that change the plan
def plans(asset):
    first = MASTER[asset][0]
    for year in 2026, 2027, 2028:
        if year < int(first[:4]) or asset in RETIRED and year == 2028: continue
        known = OPEN if year < 2028 else "20280101"
        planned = undisturbed(asset, year)
        if year == 2027 and asset in EVENTS:
            put(known, "ANLC", **planned)
            known, planned = EVENTS[asset], after_event(asset, year)
        put(max(known, first) if year == 2027 else known, "ANLC", **planned)

def undisturbed(asset, year):
    """The plan while nothing special has happened: opening values, new costs, one year of depreciation."""
    open_costs, open_dep, open_loss, _ = state(asset, month(f"{year}-01") - 1)
    months = range(month(f"{year}-01"), month(f"{year}-12") + 1)
    if year == 2027 and asset in EVENTS:
        begin, price, life = REGISTER[asset][3][0]
        dep = sum(price // life for m in months if m < month(begin) + life)
    else: dep = sum(state(asset, m)[3] for m in months)
    new = state(asset, months[-1])[0] - open_costs if open_costs == 0 else 0
    return {"bukrs": "1000", **key(asset), "gjahr": str(year), "afabe": "01",
            "kansw": open_costs, "knafa": open_dep, "kaafa": open_loss, "answl": new, "nafap": dep}

def after_event(asset, year):
    """The same row after a retirement, a late cost or an impairment. The rest of the depreciation moved with the transaction."""
    plan = undisturbed(asset, year)
    end_costs, end_dep, end_loss, _ = state(asset, month(f"{year}-12"))
    dep = sum(state(asset, m)[3] for m in range(month(f"{year}-01"), month(f"{year}-12") + 1))
    moved = end_dep - plan["knafa"] - dep
    leaving = max(plan["kansw"] - end_costs, 0) / plan["kansw"]
    earlier = -plan["knafa"] * leaving if leaving else moved
    return {**plan, "answl": end_costs - plan["kansw"], "nafap": dep,
            "nafav": earlier, "nafal": moved - earlier, "aafap": end_loss}

def plans_outside_register():
    ups = {"bukrs": "1000", **key("200015-0"), "gjahr": "2027", "afabe": "01"}
    put("20270110", "ANLC", **ups, answl=UPS, nafap=UPS // 5)
    put("20270120", "ANLC", **ups)
    line = {**ups, **key("400005-0")}
    for day, value, paid_before in (("20270210", 0, ADVANCE), ("20270305", LINE["1"], 0),
                                    ("20270420", LINE["1"] + LINE["2"], 0), ("20270615", 0, 0)):
        put(day, "ANLC", **line, answl=value, ansaz=paid_before)

# ---------- documents (ACDOCA) ----------
def document(day, number, posted, lines, period=None):
    """One journal entry. A line is (account, amount, asset or None, kind). The lines add up to zero, except in an opening."""
    assert period == 0 or sum(l[1] for l in lines) == 0, number
    for i, (gl, value, asset, kind) in enumerate(lines, 1):
        its = {**key(asset), "afabe": "01"} if asset else {}
        put(day, "ACDOCA", rldnr="0L", rbukrs="1000", gjahr=posted[:4], belnr=number, docln=f"{i:06}",
            racct=account(gl), hsl=value, rhcur="THB", budat=posted, slalittype=kind, **its,
            poper=f"{int(posted[4:6]) if period is None else period:03}")
ASSET, ORDINARY, UNPLANNED, COST = "07000", "07205", "07207", "20000"      # line item categories

def openings():
    """Period 000: the balances carried forward, one line per account and asset."""
    for year in 2026, 2027:
        lines, before = [], month(f"{year}-01") - 1
        for asset in REGISTER:
            c, dep, _, _ = state(asset, before)
            if c: lines += [(costs(asset), c, asset, ASSET), *([(depreciation(asset), -dep, asset, ASSET)] if dep else [])]
        document(OPEN, "0000000001", f"{year}0101", lines, period=0)

def buy(day, number, asset, price, *others):
    lines = [(costs(asset), price, asset, ASSET), *others]
    document(max(day, OPEN), number, day, lines + [(OTHER_SIDE, -sum(l[1] for l in lines), None, "")])
price = lambda asset: REGISTER[asset][3][0][1]

def documents():
    buy("20260101", "1900000120", "500003-0", price("500003-0"))
    buy("20260701", "1900000310", "320015-0", price("320015-0"))
    buy("20261209", "1900000452", "200012-0", price("200012-0"))
    buy("20270105", "1900000461", "310004-0", price("310004-0"))
    buy("20270110", "1900000464", "200015-0", UPS)
    document("20270120", "0100000227", "20270120",
             [(costs("320017-0"), UPS, "320017-0", ASSET), (costs("200015-0"), -UPS, "200015-0", ASSET)])
    buy("20270120", "5000000910", "200013-0", price("200013-0"))
    document("20270210", "1500000089", "20270210", [(DOWN_PAYMENT, ADVANCE, "400005-0", ASSET), (OTHER_SIDE, -ADVANCE, None, "")])
    for number, factor in ("0100000228", 10), ("0100000229", 1), ("0100000230", -10):   # one zero too many, right, reversed
        late = state("200008-0", month("2027-02"))[0] - state("200008-0", month("2027-01"))[0]
        dep = undisturbed("200008-0", 2027)["knafa"] / price("200008-0") * late
        buy("20270215", number, "200008-0", late * factor, (depreciation("200008-0"), -dep * factor, "200008-0", ASSET),
            (EARLIER_YEARS, -(late - dep) * factor, None, ""))
    buy("20270225", "0100000231", "200014-0", price("200014-0"))
    buy("20270305", "1900000506", "400005-0", LINE["1"])
    document("20270305", "1700000042", "20270305", [(OTHER_SIDE, ADVANCE, None, ""), (DOWN_PAYMENT, -ADVANCE, "400005-0", ASSET)])
    buy("20270310", "1900000509", "200012-1", price("200012-1"))
    buy("20270420", "1900000524", "400005-0", LINE["2"])
    document("20270615", "0100000245", "20270615", [(costs(a), price(a), a, ASSET) for a in ("200020-0", "200021-0")]
             + [(costs("400005-0"), -LINE["1"] - LINE["2"], "400005-0", ASSET)])
    for asset, number in (("200005-0", "1800000078"), ("200006-0", "0100000266"),
                          ("320011-0", "0100000267"), ("500003-0", "0100000289")):
        leave(asset, number, EVENTS[asset])

def leave(asset, number, day):
    """Retirement, whole or in part: costs and accumulated depreciation leave together, that of this month included."""
    m = month(f"{day[:4]}-{day[4:6]}")
    before, after = state(asset, m - 1), state(asset, m)
    dep = before[1] + after[3] - after[1]
    buy(day, number, asset, after[0] - before[0], (depreciation(asset), dep, asset, ASSET))

def runs():
    """The depreciation run of a month is posted on the second day of the next month, dated the last day of its own month."""
    first = month("2026-01")
    for m in range(first, month("2027-12") + 1):
        lines = []
        for asset in REGISTER:
            dep, loss = state(asset, m)[3], state(asset, m)[2] - state(asset, m - 1)[2]
            if dep: lines += [(expense(asset), dep, asset, COST), (depreciation(asset), -dep, asset, ORDINARY)]
            if loss > 0: lines += [(IMPAIRMENT_COST, loss, asset, COST), (IMPAIRMENT, -loss, asset, UNPLANNED)]
        document(max(day_of(m + 1, 2), OPEN), f"0{300000201 + m - first}", last_day(m), lines)

main()
