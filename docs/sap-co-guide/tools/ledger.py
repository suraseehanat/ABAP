#!/usr/bin/env python3
"""The sample figures of this book, all fictional: period 3/2027 (March) of the sample company, computed step by step.
The internal order 800012 of chapter 6 stands in CANON.md. A chapter never works out a total by hand: it takes it from here.

  ledger.py cc 1010 [plan]     cost center report of March: plan, actual, variance per cost element (order of the month-end steps)
  ledger.py items 1040 [all]   actual line items (KSB1) of a cost center: date, document, cost element, amount, offsetting account, text
                               "all" adds the lines of the month-end steps; without it: what is there before month end
  ledger.py dist | assess | repair     distribution 1090, assessment 1040, activity REPAIR: tracing factors and amounts, plan and actual
  ledger.py rates              plan price, actual price, absorption of 1010 and 1020
  ledger.py std [new]          standard cost estimates (new = costing run STD0727, valid from 01.07.2027)
  ledger.py reval              stock on 30.06.2027 and its revaluation at release
  ledger.py order 1000830      production order: plan, target, actual, goods receipt, variances by category, postings (also 1000831, 1000834)
  ledger.py varsum             production variances of all orders of March by category and profit center
  ledger.py budget             the budget story of internal order 800021 (chapter 7), step by step
  ledger.py copa | pc | fi     profit of March by product, by profit center, by G/L account
  ledger.py recon              FI against CO: every baht of expense, and what differs before the last steps
  ledger.py docs               documents of March in date order
  ledger.py check              all totals agree
Debit is plus, credit is minus."""
import sys
from collections import OrderedDict as O, defaultdict
CC = {"1010": "ฝ่ายผลิต", "1020": "ฝ่ายซ่อมบำรุง", "1030": "คลังบางนา", "1040": "สำนักงาน", "1050": "ฝ่ายขายและการตลาด", "1090": "อาคารและสาธารณูปโภค"}
CCEN = {"1010": "Production", "1020": "Maintenance", "1030": "Bangna warehouse", "1040": "Office", "1050": "Sales and marketing", "1090": "Building and utilities"}
G = {"4100100": "Revenue finished goods", "4100200": "Revenue trading goods", "4100500": "Revenue installation", "4190100": "Customer discounts",
 "5110100": "Material consumption", "5190100": "Price and prod. variances", "5190200": "Stock revaluation", "5200100": "Cost of sales", "5200300": "Cost of sales third-party", "5210100": "Goods receipt production", "5220100": "Change in work in process",
 "5300100": "Wages", "5300200": "Salaries", "5310100": "Depreciation machinery", "5310200": "Depreciation building", "5310300": "Depreciation vehicles", "5310400": "Depreciation computers", "5310600": "Depreciation low value",
 "5400100": "Cleaning", "5400200": "Office supplies", "5400500": "Office consumables", "5410100": "Travel", "5420100": "Bank fees", "5430100": "Warehouse rent", "5440100": "Software maintenance", "5440200": "Telephone and data", "5450100": "Electricity", "5460100": "Freight", "5480100": "Factory supplies",
 "9420100": "Assessment office", "9420200": "Assessment to CO-PA", "9430100": "Production activities", "9430200": "Maintenance hours", "9500100": "Order settlement"}
# ---- plan of one month (the plan of 2027 is twelve times this) ------------------------------------------------------
PLAN = {"1090": {"5450100": 40000, "5400100": 20000},
 "1010": {"5300100": 594000, "5310200": 150000, "5310100": 143000, "5310300": 15000, "5460100": 6000, "5480100": 14000},
 "1020": {"5300100": 72000, "5110100": 5000},
 "1030": {"5300100": 78000, "5430100": 60000, "5450100": 8000, "5310100": 2500, "5400200": 1500},
 "1040": {"5300200": 300000, "5310300": 25000, "5310400": 4000, "5310600": 2500, "5440100": 2000, "5400200": 7500, "5410100": 8000, "5400500": 4750, "5420100": 250},
 "1050": {"5300200": 176000, "5410100": 20000, "5440200": 6000}}
SQM = O([("1010", 3200), ("1020", 200), ("1040", 400), ("1050", 200)])           # from period 3; periods 1-2: 1040 500, 1050 100
EMP = O([("1010", 54), ("1020", 4), ("1030", 6), ("1050", 8)])                    # 1040 itself has 10 and is the sender
SHARE = 20                                                                         # percent of 1040 that is assessed
REPAIR = {"plan": O([("1010", 380), ("1030", 40)]), "actual": O([("1010", 400), ("1030", 35)])}
HOURS = {"plan": {"LABOR": 10000, "SETUP": 200}, "actual": {"LABOR": 9600, "SETUP": 192}}
EQUI = {"LABOR": 10, "SETUP": 1}   # shares of the cost, not weights per hour: SAP divides by the sum of the numbers and ignores the hours
RATE = {"LABOR": 100, "SETUP": 500, "REPAIR": 200}
# ---- actual line items from FI and MM: (date, document, type, cc, cost element, amount, offsetting account, text) -------
FI = [("03.03.2027", "1900000503", "KR", "1090", "5400100", 20000, "100020", "Cleaning whole site 03/2027"),
 ("04.03.2027", "1900000504", "KR", "1030", "5430100", 60000, "100044", "Warehouse rent 03/2027"),
 ("08.03.2027", "1900000507", "KR", "1010", "5480100", 15500, "100043", "Welding wire and gas"),
 ("10.03.2027", "1900000510", "KR", "1040", "5400200", 11300, "100021", "Printer supplies and paper"),
 ("11.03.2027", "1900000511", "KR", "1040", "5400200", 1600, "100021", "Labels and tape Bangna warehouse"),   # wrong cost center, KB61 to 1030
 ("16.03.2027", "1900000513", "KR", "1040", "5400500", 5750, "100021", "Pantry and meeting room supplies"),
 ("16.03.2027", "4900001125", "WA", "1020", "5110100", 6800, "1130600", "SP-BEARING-001 8 PC"),
 ("17.03.2027", "1900000514", "KR", "1010", "5460100", 6200, "100022", "Freight 03/2027 RH-7003-052"),
 ("19.03.2027", "100000234", "SA", "1040", "5420100", 250, "1110100", "Bank fees 02/2027"),
 ("22.03.2027", "1900000516", "KR", "1040", "5410100", 14800, "100030", "Travel ADV-7003-011"),
 ("24.03.2027", "1900000517", "KR", "1050", "5410100", 18000, "100030", "Travel ADV-7003-014"),
 ("25.03.2027", "100000236", "SA", "1010", "5300100", 594700, "2190400", "Payroll 03/2027"),
 ("25.03.2027", "100000236", "SA", "1020", "5300100", 72000, "2190400", "Payroll 03/2027"),
 ("25.03.2027", "100000236", "SA", "1030", "5300100", 73500, "2190400", "Payroll 03/2027"),
 ("25.03.2027", "100000236", "SA", "1040", "5300200", 306000, "2190400", "Payroll 03/2027"),
 ("25.03.2027", "100000236", "SA", "1050", "5300200", 176000, "2190400", "Payroll 03/2027"),
 ("31.03.2027", "100000238", "SA", "1040", "5440100", 2000, "1190100", "Recurring entry software 03/2027"),
 ("31.03.2027", "100000239", "SA", "1090", "5450100", 44000, "2190300", "Accrual electricity Rayong 03/2027"),
 ("31.03.2027", "100000239", "SA", "1030", "5450100", 7600, "2190300", "Accrual electricity Bangna 03/2027"),
 ("31.03.2027", "300000215", "AF", "1010", "5310200", 150000, "1690200", "Depreciation 03/2027"),
 ("31.03.2027", "300000215", "AF", "1010", "5310100", 144000, "1690100", "Depreciation 03/2027"),
 ("31.03.2027", "300000215", "AF", "1010", "5310300", 15000, "1690300", "Depreciation 03/2027"),
 ("31.03.2027", "300000215", "AF", "1030", "5310100", 2500, "1690100", "Depreciation 03/2027"),
 ("31.03.2027", "300000215", "AF", "1040", "5310300", 25000, "1690300", "Depreciation 03/2027"),
 ("31.03.2027", "300000215", "AF", "1040", "5310400", 4000, "1690400", "Depreciation 03/2027"),
 ("31.03.2027", "300000215", "AF", "1040", "5310600", 2500, "1690600", "Depreciation 03/2027"),
 ("31.03.2027", "1900000519", "KR", "1050", "5440200", 5800, "100045", "Telephone and data 03/2027 (entered 07.04.2027)")]
CO = [("18.03.2027", "200000331", "KB61", "1040", "5400200", -1600, "CTR 1030", "Repost line item of 1900000511"),
 ("18.03.2027", "200000331", "KB61", "1030", "5400200", 1600, "CTR 1040", "Repost line item of 1900000511"),
 ("26.03.2027", "200000338", "KB11N", "1010", "5300100", -4500, "CTR 1030", "Helper at Bangna 15-26.03.2027"),
 ("26.03.2027", "200000338", "KB11N", "1030", "5300100", 4500, "CTR 1010", "Helper at Bangna 15-26.03.2027")]
ORDER6 = [("01.03.2027", "1900000502", "KR", "800012", "5410100", 6400, "100030", "Travel fair 02/2027 ADV-7003-002")]
f0 = lambda v: f"{v:,.0f}" if abs(v - round(v)) < .005 else f"{v:,.2f}"
f2 = lambda v: f"{v:,.2f}"
def spread(total, base): n = sum(base.values()); return O((k, round(total * v / n, 2)) for k, v in base.items())
def run(kind):
    """cost center balances after each step: list of (step, cc, cost element, amount); kind = plan or actual"""
    L = []
    if kind == "plan": L += [("primary", c, a, v) for c, d in PLAN.items() for a, v in d.items()]
    else:
        L += [("primary", c, a, v) for _, _, _, c, a, v, _, _ in FI] + [("repost", c, a, v) for _, _, _, c, a, v, _, _ in CO] + [("order", "1050", "9500100", 6400)]
    bal = lambda c, a=None: sum(v for _, x, y, v in L if x == c and (a is None or y == a))
    for a in ("5450100", "5400100"):
        t = bal("1090", a); L.append(("distribution", "1090", a, -t)); L += [("distribution", c, a, v) for c, v in spread(t, SQM).items()]
    t = bal("1040") * SHARE / 100; L.append(("assessment", "1040", "9420100", -t)); L += [("assessment", c, "9420100", v) for c, v in spread(t, EMP).items()]
    for c, h in REPAIR[kind].items(): L += [("activity", c, "9430200", h * RATE["REPAIR"]), ("activity", "1020", "9430200", -h * RATE["REPAIR"])]
    for a, h in HOURS[kind].items(): L.append(("activity", "1010", "9430100", -h * RATE[a]))
    return L
def before(L, c, neg=("activity",)):   # total cost of a cost center before its own activity goes out
    return sum(v for s, x, a, v in L if x == c and not (s in neg and v < 0))
P, A = run("plan"), run("actual")
def cc(c, only=None):
    print(f"cost center {c} {CCEN[c]} ({CC[c]}) period 3/2027"); print(f"{'cost element':<36}{'actual':>14}{'plan':>14}{'variance':>12}{'  %':>8}")
    keys = list(O.fromkeys((a, v >= 0 or s in ("repost",)) for s, x, a, v in P + A if x == c)); ta = tp = 0
    for deb in (True, False):
        for a in sorted({k[0] for k in keys}):
            q = lambda L: sum(v for s, x, y, v in L if x == c and y == a and ((v >= 0 or s == "repost") == deb))
            x, y = q(A), q(P)
            if x or y: ta += x; tp += y; print(f"{a} {G[a]:<28}{f2(x):>14}{f2(y):>14}{f2(x - y):>12}{(f'{100 * (x - y) / abs(y):.1f}' if y else '-'):>8}")
        if deb: print(f"{'= debit':<36}{f2(ta):>14}{f2(tp):>14}{f2(ta - tp):>12}")
    print(f"{'= balance':<36}{f2(ta):>14}{f2(tp):>14}{f2(ta - tp):>12}   (before the assessment to CO-PA)")
def items(c, full=False):
    r = [x for x in FI + CO if x[3] == c]; r.sort(key=lambda x: (x[0][3:5], x[0][:2], x[1]))
    for d, n, t, _, a, v, o, txt in r: print(f"{d}  {n:<11}{t:<6}{a} {G[a]:<26}{f2(v):>13}  {o:<9} {txt}")
    s = sum(x[5] for x in r)
    if full:
        for st, x, a, v in A:
            if x == c and st not in ("primary", "repost"):
                s += v
                if v < 0 and st in ("distribution", "assessment"):   # the sender shows one credit line per receiver
                    for r2 in (SQM if st == "distribution" else EMP): w = -next(q for t, y, b, q in A if t == st and y == r2 and b == a); print(f"31.03.2027  {DOCNO[st]:<17}{a} {G[a]:<26}{f2(w):>13}  CTR {r2}  {st}")
                    continue
                print(f"31.03.2027  {DOCNO[st]:<17}{a} {G[a]:<26}{f2(v):>13}  {st}")
    print(f"{'total':<56}{f2(s):>13}")
DOCNO = {"order": "400000139", "distribution": "600000031", "assessment": "600000032", "activity": "500000207/214"}
def alloc(kind):
    for L, n in ((P, "plan"), (A, "actual")):
        print(n)
        if kind == "dist":
            for a in ("5450100", "5400100"):
                t = -next(v for s, c, y, v in L if s == "distribution" and c == "1090" and y == a); print(f"  {a} {G[a]} {f2(t)} / {sum(SQM.values()):,} M2 = {t / sum(SQM.values()):.2f} per M2:", "  ".join(f"{c} {v:,} M2 {f2(x)}" for (c, v), x in zip(SQM.items(), spread(t, SQM).values())))
            print("  both:", "  ".join(f"{c} {f2(sum(v for s, x, _, v in L if s == 'distribution' and x == c))}" for c in SQM))
        if kind == "assess":
            t = -next(v for s, c, y, v in L if s == "assessment" and v < 0); print(f"  1040 before {f2(t * 100 / SHARE)} x {SHARE}% = {f2(t)} / {sum(EMP.values())} persons = {f2(t / sum(EMP.values()))}:", "  ".join(f"{c} {v} {f2(x)}" for (c, v), x in zip(EMP.items(), spread(t, EMP).values())), f"| stays on 1040 {f2(t * 100 / SHARE - t)}")
        if kind == "repair": print(" ", "  ".join(f"{c} {h} h {f2(h * 200)}" for c, h in REPAIR[n].items()), "total", sum(REPAIR[n].values()), "h", f2(sum(REPAIR[n].values()) * 200))
    if kind == "repair": print("KB21N: 12.03.2027 document 500000207 press brake repair 24 h to 1010 = 4,800.00 | 31.03.2027 document 500000214 rest of March 376 h to 1010 = 75,200.00 and 35 h to 1030 = 7,000.00")
def rates():
    for L, n in ((P, "plan"), (A, "actual")):
        t = before(L, "1010"); h = HOURS[n]; e = sum(EQUI.values()); print(f"1010 {n}: cost {f2(t)} split 10 : 1 by equivalence number | " + " | ".join(f"{k} {f2(t * EQUI[k] / e)} / {h[k]:,} h = {t * EQUI[k] / e / h[k]:.2f}" for k in h))
    print("     why 10 and 1: one setup hour is meant to cost as much as 5 labor hours, 10,000 h x 1 against 200 h x 5 = 10,000 : 1,000 = 10 : 1 (the system does not multiply by hours itself; 1 and 5 would give LABOR 18.33 and SETUP 4,583.33)")
    b = sum(HOURS["actual"][k] * RATE[k] for k in HOURS["actual"]); t = before(A, "1010"); print(f"1010 charged to orders at plan price {f2(b)} (LABOR 9,600 h {f2(960000)} + SETUP 192 h {f2(96000)}) | left on 1010 {f2(t - b)} = spending {f2(t - 1100000)} + fewer hours {f2(1100000 - b)}")
    print(f"     if revaluated with CON2: LABOR 9,600 h x 5.00 = 48,000.00 + SETUP 192 h x 25.00 = 4,800.00, together {f2(9600 * 5 + 192 * 25)} would go to the orders")
    for L, n in ((P, "plan"), (A, "actual")): h = sum(REPAIR[n].values()); t = before(L, "1020"); print(f"1020 {n}: cost {f2(t)} | {h} h | " + ("price" if n == "plan" else "cost per hour worked out by hand (KSII leaves REPAIR at the plan price, no actual price indicator)") + f" {t / h:.4f} | charged {f2(h * 200)} | left {f2(t - h * 200)}")
# ---- standard cost ------------------------------------------------------------------------------------------------------
STD = {"old": dict(steel=45, lock=120, carton=30, labor=100, setup=500, ext=1), "new": dict(steel=48, lock=123, carton=30, labor=105, setup=525, ext=1.05)}
def std(w="old"):
    s = STD[w]; fr = [("Raw material", 12 * s["steel"], f"RM-STEEL-001 12 KG x {f2(s['steel'])}"), ("Production labor", 1.6 * s["labor"], f"WELD01 LABOR 1.6 h x {f2(s['labor'])}")]
    cab = lambda steel, h: [("Raw material", steel * s["steel"], ""), ("Purchased parts", s["lock"], "TG-LOCK-001 1 PC"), ("Packaging", s["carton"], "PK-CARTON-001 1 PC"), ("Setup", s["setup"] / 10, "ASSY01 SETUP 1 h per 10 PC"), ("Production labor", h * s["labor"], "")]
    fg = [fr[0], *cab(12, 0)[1:4], ("Production labor", 2.6 * s["labor"], "WELD01 1.6 h + ASSY01 1.0 h")]
    f3 = cab(18, 2.4); f3[0] = ("Raw material", 18 * s["steel"], f"RM-STEEL-001 18 KG x {f2(s['steel'])}"); f3[4] = ("Production labor", 2.4 * s["labor"], "2.4 h")
    c1 = [("Raw material", 16 * s["steel"], f"RM-STEEL-001 16 KG x {f2(s['steel'])}"), ("Purchased parts", s["lock"], ""), ("Packaging", s["carton"], ""), ("Production labor and setup", 730 * s["ext"], "")]
    return O([("SF-FRAME-001", fr), ("FG-CABINET-001", fg), ("FG-CABINET-002", f3), ("FG-CABINET-C01", c1)])
def showstd(w):
    for m, l in std(w).items(): print(m, f2(sum(x[1] for x in l))); [print(f"    {n:<28}{f2(v):>10}  {t}") for n, v, t in l]
    if w == "new": print("planned prices from 01.07.2027: steel 48.00 (45.00) lock 123.00 (120.00) carton 30.00 | KP26 July to December: LABOR 105.00 SETUP 525.00")
STOCK = O([("SF-FRAME-001", (80, "1130200")), ("FG-CABINET-001", (240, "1130300")), ("FG-CABINET-002", (20, "1130300"))])
def reval():
    a, b = std("old"), std("new"); acc = defaultdict(float)
    for m, (q, k) in STOCK.items(): o, n = (sum(x[1] for x in z[m]) for z in (a, b)); acc[k] += q * (n - o); print(f"{m:<16}{q:>4} PC  {f2(o)} -> {f2(n)}  difference {f2(n - o)}  revaluation {f2(q * (n - o))}")
    print("release 01.07.2027:", "  ".join(f"Dr {k} {f2(v)}" for k, v in acc.items()), f"  Cr 5190200 {f2(sum(acc.values()))}"); return sum(acc.values())
# ---- production orders: item (name, cost element, unit, plan qty, qty inside the goods receipt at standard price, plan price, actual qty, actual price) ---
# Target cost (version 0): costs that vary with quantity for the quantity delivered; setup in full, once. The goods receipt credits setup ten times for 100 PC: that difference is the lot size variance.
ORD = {"1000830": dict(mat="SF-FRAME-001", qty=100, gr=100, std=700, days="release 08.03 issue 08.03 confirm 08-11.03 receipt 12.03.2027", items=[("RM-STEEL-001", "5110100", "KG", 1200, 1200, 45, 1230, 46), ("1010 LABOR (WELD01)", "9430100", "H", 160, 160, 100, 165, 100)],
  mdoc="issue 4900001098 08.03.2027, receipt 5000005921 12.03.2027", sdoc="3500000021", co="400000145", raw={"1130100": 1230 * 46}, st="1130200"),
 "1000831": dict(mat="FG-CABINET-001", qty=100, gr=100, std=1000, days="release and issue 15.03, confirm 15-17.03, receipt 17.03.2027", items=[("SF-FRAME-001", "5110100", "PC", 100, 100, 700, 100, 700), ("TG-LOCK-001", "5110100", "PC", 100, 100, 120, 102, 123), ("PK-CARTON-001", "5110100", "PC", 100, 100, 30, 100, 30), ("1010 SETUP (ASSY01)", "9430100", "H", 1, 10, 500, 1.5, 500), ("1010 LABOR (ASSY01)", "9430100", "H", 100, 100, 100, 106, 100)],
  mdoc="issue 4900001118 15.03.2027, receipt 5000005934 17.03.2027", sdoc="3500000022", co="400000146", raw={"1130200": 70000, "1130400": 12546, "1130500": 3000}, st="1130300"),
 "1000834": dict(mat="FG-CABINET-001", qty=60, gr=20, std=1000, days="release and issue 29.03, first receipt 20 PC 31.03, last receipt 40 PC 02.04.2027", items=[("SF-FRAME-001", "5110100", "PC", 60, 60, 700, 60, 700), ("TG-LOCK-001", "5110100", "PC", 60, 60, 120, 60, 123), ("PK-CARTON-001", "5110100", "PC", 60, 60, 30, 60, 30), ("1010 SETUP (ASSY01)", "9430100", "H", 1, 6, 500, 1, 500), ("1010 LABOR (ASSY01)", "9430100", "H", 60, 60, 100, 40, 100)],
  mdoc="issue 4900001163 29.03.2027, receipt 5000005958 31.03.2027 (20 PC)", sdoc="3500000023", co="", raw={"1130200": 42000, "1130400": 7380, "1130500": 1800}, st="1130300")}
def variances(no):
    o = ORD[no]; r = O([("input price", 0), ("input quantity", 0), ("lot size", 0)])
    for n, a, u, pq, tq, pp, aq, ap in o["items"]:
        r["input price"] += (ap - pp) * aq
        if pq != tq: r["lot size"] += (pq - tq) * pp; r["input quantity"] += (aq - pq) * pp   # setup: fixed per order, target scales with lots of 10
        else: r["input quantity"] += (aq - tq) * pp
    return r
def order(no):
    o = ORD[no]; gr = o["gr"] * o["std"]; k = o["gr"] / o["qty"]; tq = lambda i: i[3] if "SETUP" in i[0] else i[3] * k
    act = sum(i[6] * i[7] for i in o["items"]); tgt = sum(tq(i) * i[5] for i in o["items"]); pl = sum(i[3] * i[5] for i in o["items"])
    print(f"{no} {o['mat']} {o['qty']} PC | {o['days']} | {o['mdoc']}"); print(f"{'':<24}{'plan qty':>10}{'plan':>12}{'target qty':>12}{'target':>12}{'act. qty':>10}{'price':>9}{'actual':>12}{'act-target':>12}")
    for i in o["items"]: n, a, u, pq, sq, pp, aq, ap = i; t = tq(i); print(f"{n:<24}{f0(pq):>8} {u:<2}{f2(pq * pp):>11}{f0(t):>10} {u:<2}{f2(t * pp):>11}{aq:>8} {u:<2}{f2(ap):>8}{f2(aq * ap):>12}{f2(aq * ap - t * pp):>12}")
    print(f"{'total':<24}{'':>10}{f2(pl):>12}{'':>12}{f2(tgt):>12}{'':>19}{f2(act):>12}{f2(act - tgt):>12}"); print(f"target cost is for the {o['gr']} PC delivered | goods receipt {o['gr']} PC x {f2(o['std'])} = {f2(gr)} | balance of the order {f2(act - gr)}")
    if o["gr"] == o["qty"]:
        v = variances(no); print("variances:", "  ".join(f"{k} {f2(x)}" for k, x in v.items()), "| total", f2(sum(v.values())), f"(against target {f2(act - tgt)}, lot size = target - goods receipt = {f2(tgt - gr)})"); b = act - gr
        for n, a, u, pq, sq, pp, aq, ap in o["items"]: print(f"    {n:<24} price ({f2(ap)} - {f2(pp)}) x {f0(aq)} = {f2((ap - pp) * aq)}   quantity ({f0(aq)} - {f0(pq)}) x {f2(pp)} = {f2((aq - pq) * pp)}")
        print(f"settlement {o['sdoc']} (CO {o['co']}) 31.03.2027: " + (f"Dr 5190100 {f2(b)} Cr 5210100 {f2(b)}" if b > 0 else f"Dr 5210100 {f2(-b)} Cr 5190100 {f2(-b)}"))
        assert abs(sum(v.values()) - b) < .005 and abs(v["lot size"] - (tgt - gr)) < .005
    else: print(f"WIP 31.03.2027 {f2(act)} - {f2(gr)} = {f2(act - gr)} | posting {o['sdoc']}: Dr 1130800 {f2(act - gr)} Cr 5220100 {f2(act - gr)} | April: 21 h LABOR 2,100.00, receipt 40 PC 40,000.00, WIP goes back to zero, variance {f2(act + 2100 - 60000)}")
    print("issue: Dr 5110100", f2(sum(o["raw"].values())), " ".join(f"Cr {k} {f2(v)}" for k, v in o["raw"].items()), f"| receipt: Dr {o['st']} {f2(gr)} Cr 5210100 {f2(gr)}")
VARSUM = O([("Input price variance", (9800, 9100, 700)), ("Resource-usage variance", (1250, 1250, 0)), ("Input quantity variance", (21400, 20400, 1000)), ("Lot size variance", (-12900, -12700, -200)), ("Scrap variance", (2600, 2600, 0)), ("Remaining variance", (1850, 1750, 100))])
def varsum():
    print(f"24 orders finished in March (one more, 1000834, is work in process)\n{'category':<28}{'total':>12}{'PC 1000':>12}{'PC 1200':>12}")
    for k, v in VARSUM.items(): print(f"{k:<28}" + "".join(f"{f2(x):>12}" for x in v))
    print(f"{'total':<28}" + "".join(f"{f2(sum(v[i] for v in VARSUM.values())):>12}" for i in range(3))); a, b = variances("1000830"), variances("1000831"); print("of which 1000830", dict(a), "1000831", dict(b), "| the other 22 orders", f2(24000 - 3080 + 3104))
# ---- budget story ---------------------------------------------------------------------------------------------------------
BUD = [("08.04.2027", "KO01 KO22", "order 800021 Dealer open house 05/2027 released, budget 2027", 90000, 0, 0), ("19.04.2027", "ME21N", "PO 4500001402 vendor 100042 stage and decoration 42,000.00", 0, 42000, 0), ("22.04.2027", "ME21N", "PO 4500001405 vendor 100046 catering 36,000.00", 0, 36000, 0),
 ("27.04.2027", "ME21N", "PO 4500001409 vendor 100041 invitation cards 15,000.00: stopped, 93,000 of 90,000 = 103.3%", 0, 0, 0), ("28.04.2027", "KO24", "supplement 10,000.00", 10000, 0, 0), ("28.04.2027", "ME21N", "PO 4500001409 saved with a warning", 0, 15000, 0),
 ("14.05.2027", "MIRO", "invoice 5105601452 invitation cards 15,000.00", 0, -15000, 15000), ("01.06.2027", "MIRO", "invoice 5105601466 stage 42,000.00", 0, -42000, 42000), ("02.06.2027", "MIRO", "invoice 5105601467 catering 37,500.00 (more guests), PO item 36,000.00 closed", 0, -36000, 37500), ("04.06.2027", "FB60", "travel 6,000.00 vendor 100030: stopped, 100,500 of 100,000 = 100.5% (Thursday 03.06. is a holiday)", 0, 0, 0), ("08.06.2027", "KO24", "second supplement 1,000.00", 1000, 0, 0), ("08.06.2027", "FB60", "FI 1900000563 travel 6,000.00 posted with a warning", 0, 0, 6000)]
def budget():
    b = c = a = 0; print("tolerance limits of budget profile ZMK1: 90% warning, 100% error | event on Saturday 29.05.2027")
    for d, t, x, db, dc, da in BUD: b += db; c += dc; a += da; print(f"{d} {t:<10}{x:<92} budget {f2(b):>11} commitment {f2(c):>10} actual {f2(a):>10} assigned {f2(a + c):>10} = {100 * (a + c) / b:5.1f}% available {f2(b - a - c):>10}")
# ---- profit of March ----------------------------------------------------------------------------------------------------
SALES = [("FG-CABINET-001", "1000", 3000, 1500, 132000, 1000), ("FG-CABINET-002", "1000", 300, 1850, 8000, 1250), ("SV-INSTALL-001", "1000", 1, 8000, 0, 0), ("FG-CABINET-C01", "1200", 120, 2400, 5000, 1600), ("TG-LOCK-001", "1300", 400, 180, 3000, 120), ("TG-SAFE-001", "1300", 10, 9500, 0, 7200)]
PCN = {"1000": "Standard cabinets", "1200": "Made-to-order", "1300": "Trading goods"}
LEFT = {c: sum(v for _, x, _, v in A if x == c) for c in CC}
KEU5 = O([("1040", (90, 5, 5)), ("1050", (90, 5, 5)), ("1030", (80, 0, 20)), ("1010", (96, 4, 0)), ("1020", (100, 0, 0))]); VF = {"1010": "VV220", "1020": "VV220", "1030": "VV200", "1040": "VV210", "1050": "VV200"}
def pcs():
    r = O((p, defaultdict(float)) for p in PCN)
    for m, p, q, pr, d, c in SALES: r[p]["VV010 Gross revenue"] += q * pr; r[p]["VV020 Customer discount"] -= d; r[p]["VV100 Cost of sales"] -= q * c
    for i, p in enumerate(PCN):
        r[p]["VV110 Production variance"] -= {"1000": 22400, "1200": 1600, "1300": 0}[p]
        for c, s in KEU5.items(): r[p][{"VV200": "VV200 Selling and distribution", "VV210": "VV210 Administration", "VV220": "VV220 Under-absorption"}[VF[c]]] -= LEFT[c] * s[i] / 100
    return r
def pc():
    r = pcs(); rows = list(O.fromkeys(k for d in r.values() for k in d)); print(f"{'':<34}" + "".join(f"{p + ' ' + PCN[p][:9]:>16}" for p in r) + f"{'total':>16}")
    for k in rows:
        print(f"{k:<34}" + "".join(f"{f2(r[p][k]):>16}" for p in r) + f"{f2(sum(r[p][k] for p in r)):>16}")
        if k.startswith("VV100"): print(f"{'= gross margin':<34}" + "".join(f"{f2(sum(r[p][x] for x in rows[:3])):>16}" for p in r) + f"{f2(sum(r[p][x] for p in r for x in rows[:3])):>16}")
    print(f"{'= operating profit':<34}" + "".join(f"{f2(sum(r[p].values())):>16}" for p in r) + f"{f2(sum(sum(r[p].values()) for p in r)):>16}")
def copa():
    print(f"{'product':<16}{'PC':<6}{'qty':>6}{'VV010':>14}{'VV020':>12}{'VV100':>14}{'margin':>14}{'%':>7}")
    for m, p, q, pr, d, c in SALES: n = q * pr - d; print(f"{m:<16}{p:<6}{q:>6,}{f2(q * pr):>14}{f2(d):>12}{f2(q * c):>14}{f2(n - q * c):>14}{100 * (n - q * c) / n:>6.1f}%")
    t = [sum(x) for x in zip(*[(q * pr, d, q * c) for m, p, q, pr, d, c in SALES])]; print(f"{'total':<28}{f2(t[0]):>14}{f2(t[1]):>12}{f2(t[2]):>14}{f2(t[0] - t[1] - t[2]):>14}")
    print("KEU5 cycle, document 600000035 (rerun after 1900000519), percentages 1000/1200/1300:"); [print(f"   {c} {CCEN[c]:<24}{f2(LEFT[c]):>13}  {VF[c]}  {s[0]}/{s[1]}/{s[2]}  ->  " + "  ".join(f2(LEFT[c] * x / 100) for x in s)) for c, s in KEU5.items()]; print(f"   total {f2(sum(LEFT.values())):>32}")
MAT, GR, WIP, VAR = 4570680, 5567000, 35680, 24000   # all production orders of March: issues, receipts, WIP at the end (nothing at the start), variances settled
def fi():
    b = defaultdict(float)
    for m, p, q, pr, d, c in SALES: b["4100500" if m.startswith("SV") else "4100200" if p == "1300" else "4100100"] -= q * pr; b["4190100"] += d; b["5200300" if m == "TG-SAFE-001" else "5200100"] += q * c
    for _, _, _, _, a, v, _, _ in FI + ORDER6: b[a] += v
    b["5110100"] += MAT; b["5210100"] -= GR + VAR; b["5190100"] += VAR; b["5220100"] -= WIP
    return b
def showfi():
    b = fi(); [print(f"{k} {G[k]:<30}{f2(b[k]):>16}") for k in sorted(b)]; print(f"{'profit (credit is minus)':<38}{f2(sum(b.values())):>16}")
def recon():
    b = fi(); prim = sum(x[5] for x in FI); print("primary cost on cost centers", f2(prim), "+ on internal order 800012", f2(6400), "=", f2(prim + 6400))
    act = 1056000; print("charged from 1010 to production orders", f2(act), "| left on cost centers for CO-PA", f2(sum(LEFT.values())), "=", f2(prim + 6400 - act)); print("production in FI: issues", f2(MAT), "- receipts", f2(GR), "- WIP", f2(WIP), "=", f2(MAT - GR - WIP), "= variances", f2(VAR), "- activities", f2(act))
    print("FI profit", f2(-sum(b.values())), "| CO-PA profit", f2(sum(sum(d.values()) for d in pcs().values())))
    print("evening of 07.04.2027, before the KEU5 rerun: 1900000519 adds 5,800.00 on 1050 after the first run -> CO-PA shows", f2(sum(sum(d.values()) for d in pcs().values()) + 5800), "and FI", f2(-sum(b.values())), "| difference", f2(5800), "= balance of 1050")
def docs():
    r = [(d, n, t, f"{c} {a} {f2(v)} {x}") for d, n, t, c, a, v, o, x in FI + CO + ORDER6]; r.sort(key=lambda x: (x[0][3:5], x[0][:2], x[1])); [print(*x) for x in r]
    print("month end: 400000139 KO88 order 800012 (01.04) | 600000031 KSV5, 600000032 KSU5 (02.04) | 500000207 (12.03), 500000214 (31.03) KB21N | 3500000021 3500000022 3500000023 CO88 (05.04) with CO 400000145 400000146 | 600000033 KEU5 (07.04), reversed by 600000034, run again as 600000035 (08.04)")
def check():
    assert sum(before(P, "1010") for _ in [0]) == 1100000 and round(before(A, "1010"), 2) == 1108800 and before(P, "1020") == 84000 and round(before(A, "1020"), 2) == 86200
    assert round(sum(v for _, c, a, v in A if c == "1040" and a != "9420100"), 2) == 378000 and LEFT == {"1010": 52800, "1020": -800, "1030": 163000, "1040": 302400, "1050": 217800, "1090": 0}, LEFT
    assert [sum(x[1] for x in l) for l in std().values()] == [700, 1000, 1250, 1600] and [round(sum(x[1] for x in l), 2) for l in std("new").values()] == [744, 1054.5, 1321.5, 1687.5]
    assert sum(v[0] for v in VARSUM.values()) == VAR and sum(v[1] for v in VARSUM.values()) == 22400 and sum(v[2] for v in VARSUM.values()) == 1600
    assert abs(MAT + 1056000 - GR - WIP - VAR) < .01 and abs(-sum(fi().values()) - sum(sum(d.values()) for d in pcs().values())) < .01 and round(-sum(fi().values()), 2) == 923800
    assert sum(x[5] for x in FI if x[4].startswith("5310")) == 343000   # docs/sap-aa-guide/tools/register.py 2027-03-31
    n = [x[1] for x in FI + ORDER6]; assert all(len({(y[0], y[2]) for y in FI + ORDER6 if y[1] == x}) == 1 for x in n)
    print("all totals agree: profit of March 923,800.00 in FI and in CO-PA")
def main(a):
    if not a: sys.exit(__doc__)
    k = a[0]
    if k == "cc": cc(a[1])
    elif k == "items": items(a[1], len(a) > 2)
    elif k in ("dist", "assess", "repair"): alloc(k)
    elif k == "rates": rates()
    elif k == "std": showstd("new" if len(a) > 1 else "old")
    elif k == "reval": reval()
    elif k == "order": order(a[1] if len(a) > 1 and a[1] in ORD else sys.exit("ledger.py order " + " | ".join(ORD)))
    elif k in ("varsum", "budget", "copa", "pc", "recon", "docs", "check"): globals()[k]()
    elif k == "fi": showfi()
    else: sys.exit(__doc__)
if __name__ == "__main__": main(sys.argv[1:])
