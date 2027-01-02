#!/usr/bin/env python3
"""The sample figures of this book, all fictional: planning and production of the sample company from 24.05. to 01.07.2027.
It keeps every stock movement, order, purchase order and sales order of the story, and runs a small MRP on the state of any morning or evening.
A chapter never works out a quantity, a date or a total by hand: it takes it from here. What is not in here is said with "สมมติว่า" and has no document number.

  ledger.py days                        factory calendar: working days and holidays 04-08/2027
  ledger.py master                      materials, BOM, routing, MRP settings, work centers
  ledger.py demand 25.05                independent requirements after consumption by the sales orders known on that morning (also 07.06 ...)
  ledger.py mrp 25.05 [MATERIAL]        MD04 after the MRP run on that morning: elements, available quantity, exception (all materials, or one)
  ledger.py mrp 07.06pm [MATERIAL]      the same with everything that happened during that day ("pm" = end of the day)
  ledger.py net 25.05 MATERIAL          the same run explained: requirement, available before, shortage, lot size, proposal, dates
  ledger.py load 21.06 WELD01           capacity of a work center in that week before levelling (planning state 11.06.), day by day; "after" adds the levelling of chapter 8
  ledger.py orders [30.06]              production orders with status on that day (end of the day)
  ledger.py order 1000905               one order: dates, components, operations, confirmations, goods movements, hours and money at standard prices
  ledger.py stock MATERIAL              stock card: every movement with the balance
  ledger.py po | so                     purchase requisitions and orders | sales orders and deliveries
  ledger.py day 17.06                   everything that happens on one day
  ledger.py scrap                       frames in, good, scrap, rework per order
  ledger.py kpi                         June in figures: finish date against last receipt, hours plan and actual, scrap, open orders on 30.06.
  ledger.py outside                     chapter 15: external operation of order 1000899, subcontracting purchase order 4500001512
  ledger.py docs                        every document number of the book
  ledger.py check                       all totals agree, and every converted order equals what MRP had proposed"""
import signal, sys
signal.signal(signal.SIGPIPE, signal.SIG_DFL)   # quiet when piped into head
from collections import OrderedDict as O, defaultdict
from datetime import date, timedelta
D = lambda s: date(2027, int(s[3:5]), int(s[:2]))
F = lambda d: d.strftime("%d.%m.%Y")
S = lambda d: d.strftime("%d.%m")
HOL = {D(x): n for x, n in [("06.04", "Chakri Day"), ("13.04", "Songkran"), ("14.04", "Songkran"), ("15.04", "Songkran"), ("03.05", "Labour Day (substitute)"), ("04.05", "Coronation Day"), ("20.05", "Visakha Bucha"), ("03.06", "Queen's birthday"), ("19.07", "Asalha Bucha (substitute)"), ("28.07", "King's birthday"), ("12.08", "Mother's Day")]}
DAY = ["Mon", "Tue", "Wed", "Thu", "Fri", "Sat", "Sun"]
work = lambda d: d.weekday() < 5 and d not in HOL
def wd(d, n):
    """n working days from d (n < 0: back)"""
    s = 1 if n > 0 else -1
    while n:
        d += timedelta(s)
        if work(d): n -= s
    return d
def prev_work(d):
    while not work(d): d -= timedelta(1)
    return d
FG, F2, F3, FR, LO, CA, ST = "FG-CABINET-001", "FG-CABINET-002", "FG-CABINET-003", "SF-FRAME-001", "TG-LOCK-001", "PK-CARTON-001", "RM-STEEL-001"
NAME = {FG: "Steel cabinet 2 doors", F2: "Steel cabinet 3 doors", F3: "Steel cabinet 2 doors, coated", FR: "Cabinet frame welded", LO: "Cabinet lock set", CA: "Carton box cabinet", ST: "Steel sheet 1.2 mm"}
UNIT = defaultdict(lambda: "PC", {ST: "KG"})
STD = {FG: 1000, F2: 1250, F3: 1200, FR: 700, LO: 120, CA: 30, ST: 45}
NEW = {**STD, FG: 1054.5, F2: 1321.5, FR: 744}      # from 01.07.2027, costing run of the CO book (without the 3 % scrap)
BOM = {FG: O([(FR, 1), (LO, 1), (CA, 1)]), F2: O([(ST, 18), (LO, 1), (CA, 1)]), F3: O([(FR, 1), (LO, 1), (CA, 1)]), FR: O([(ST, 12)])}
# routing: operation, work center, text, setup h, labor h per piece
RT = {FR: [("0010", "BEND01", "Cut and bend", 0, .4), ("0020", "WELD01", "Weld and grind", 0, 1.2)],
      FG: [("0010", "ASSY01", "Assemble and pack", 1, 1.0)],
      F2: [("0010", "BEND01", "Cut and bend", 0, .4), ("0020", "WELD01", "Weld body", 0, 1.0), ("0030", "ASSY01", "Assemble and pack", 1, 1.0)],
      F3: [("0010", "ASSY01", "Prepare frame", 0, .2), ("0020", "EXTERNAL", "Powder coating (vendor 100050)", 0, 0), ("0030", "ASSY01", "Assemble and pack", 1, 1.0)]}
WC = {"BEND01": 5, "WELD01": 8, "ASSY01": 8}          # persons, each 8 h a day
MAKE = {FG: 2, FR: 3, F2: 5, F3: 8}                   # in-house production time, working days
BUY = {ST: (14, 1, 500), CA: (7, 1, 0), LO: (7, 1, 0)}  # planned delivery time (calendar days), GR processing (working days), rounding value; purchasing department 1 working day
RATE = {"LABOR": 100, "SETUP": 500}
# ---- demand -------------------------------------------------------------------------------------------------------------------------------
PIR = [(D(x), 100) for x in ("07.06", "14.06", "21.06", "24.06", "28.06", "01.07", "05.07", "08.07", "12.07", "15.07")]   # MD61 on 24.05.
# sales order: number, entered, customer, material, quantity, material availability date, deliveries [(day, quantity)]
SO = [("12427", "17.05", "200001", FG, 100, "07.06", [("07.06", 100)]), ("12428", "17.05", "200003", F3, 40, "11.06", [("11.06", 40)]), ("12429", "21.05", "200002", F2, 40, "29.06", [("29.06", 40)]),
      ("12430", "24.05", "200004", LO, 100, "02.06", [("02.06", 100)]), ("12431", "24.05", "200002", FG, 60, "16.06", [("16.06", 60)]), ("12435", "01.06", "200001", FG, 100, "21.06", [("21.06", 97), ("22.06", 3)]),
      ("12438", "07.06", "200004", FG, 40, "11.06", [("11.06", 40)]), ("12441", "08.06", "200003", FG, 100, "24.06", [("24.06", 98), ("25.06", 2)]), ("12444", "14.06", "200001", FG, 100, "28.06", [("28.06", 100)]),
      ("12446", "18.06", "200002", FG, 90, "01.07", [("01.07", 90)])]
# ---- opening stock on the morning of 25.05. ------------------------------------------------------------------------------------------------
OPEN = {FG: 140, F2: 0, F3: 0, FR: 100, LO: 290, CA: 140, ST: 900}
# ---- production orders: number: material, good quantity, planned scrap, created, released, start, finish, comps issued, confirmations, receipts, teco
# confirmation: day, operation, yield, scrap, rework, hours (labor), setup hours, text
class Ord:
    def __init__(s, no, mat, good, cre, rel, start, fin, scr=0, conf=(), gr=(), gi=(), teco=None, cn=0, opdates=None, scrfrom=None):
        s.no, s.mat, s.good, s.scr, s.cre, s.rel, s.start, s.fin, s.teco, s.cn = no, mat, good, scr, D(cre), D(rel) if rel else None, D(start), D(fin), D(teco) if teco else None, cn
        s.conf = [(D(c[0]),) + tuple(c[1:]) for c in conf]; s.gr = [(D(a), b, c) for a, b, c in gr]; s.gi = [(D(a), m, q, c) for a, m, q, c in gi]; s.opd = opdates or {}; s.scrfrom = D(scrfrom) if scrfrom else None
    def total(s, d=None): return s.good + (s.scr if not s.scrfrom or d is None or d >= s.scrfrom else 0)
ORD = O((o.no, o) for o in [
 Ord("1000893", F2, 20, "10.05", "11.05", "13.05", "21.05", gr=[("21.05", 18, "-")], teco="07.06", cn=21485),
 Ord("1000899", F3, 40, "24.05", "28.05", "31.05", "11.06", cn=21498, opdates={"0010": "31.05", "0020": "01.06", "0030": "09.06"}, teco="23.06",
     conf=[("31.05", "0010", 40, 0, 0, 8.5, 0), ("09.06", "0030", 26, 0, 0, 27, 1), ("10.06", "0030", 14, 0, 0, 14, 0)], gr=[("09.06", 26, "5000006088"), ("10.06", 14, "5000006094")],
     gi=[("31.05", FR, 40, "4900001287"), ("09.06", LO, 40, "4900001321"), ("09.06", CA, 26, "4900001322"), ("10.06", CA, 14, "4900001329")]),
 Ord("1000903", FG, 60, "09.06", "11.06", "14.06", "16.06", cn=21503, teco="23.06", conf=[("14.06", "0010", 40, 0, 0, 41, 1), ("15.06", "0010", 20, 0, 0, 19.5, 0)], gr=[("14.06", 40, "5000006109"), ("15.06", 20, "5000006115")],
     gi=[("14.06", FR, 60, "4900001340"), ("14.06", LO, 60, "4900001340"), ("14.06", CA, 40, "4900001344"), ("15.06", CA, 20, "4900001351")]),
 Ord("1000905", FR, 100, "09.06", "11.06", "14.06", "17.06", cn=21507, teco="23.06", conf=[("14.06", "0010", 100, 0, 0, 41, 0), ("15.06", "0020", 49, 1, 0, 62, 0), ("16.06", "0020", 48, 2, 0, 61, 0)], gr=[("17.06", 97, "5000006127")], gi=[("14.06", ST, 1200, "4900001342")]),
 Ord("1000906", FG, 100, "09.06", "16.06", "17.06", "21.06", cn=21510, teco="23.06", conf=[("17.06", "0010", 50, 0, 0, 51, 1), ("18.06", "0010", 47, 0, 0, 48, 0), ("22.06", "0010", 3, 0, 0, 3, 0)], gr=[("17.06", 50, "5000006129"), ("18.06", 47, "5000006133"), ("22.06", 3, "5000006151")],
     gi=[("17.06", FR, 97, "4900001358"), ("17.06", LO, 100, "4900001358"), ("17.06", CA, 50, "4900001361"), ("18.06", CA, 47, "4900001366"), ("22.06", FR, 3, "4900001383"), ("22.06", CA, 3, "4900001385")]),
 Ord("1000908", FR, 100, "09.06", "16.06", "17.06", "22.06", cn=21513, conf=[("17.06", "0010", 100, 0, 0, 40.5, 0), ("18.06", "0020", 49, 1, 0, 61, 0), ("21.06", "0020", 49, 1, 0, 60, 0)], gr=[("22.06", 98, "5000006148")], gi=[("17.06", ST, 1200, "4900001359")]),
 Ord("1000909", FG, 100, "16.06", "18.06", "22.06", "24.06", cn=21516, conf=[("22.06", "0010", 50, 0, 0, 50.5, 1), ("23.06", "0010", 48, 0, 0, 48, 0), ("25.06", "0010", 2, 0, 0, 2, 0)], gr=[("22.06", 50, "5000006150"), ("23.06", 48, "5000006156"), ("25.06", 2, "5000006170")],
     gi=[("22.06", FR, 98, "4900001382"), ("22.06", LO, 100, "4900001382"), ("22.06", CA, 50, "4900001386"), ("23.06", CA, 48, "4900001392"), ("24.06", FR, 2, "4900001397"), ("25.06", CA, 2, "4900001404")]),
 Ord("1000910", FR, 100, "16.06", "18.06", "21.06", "24.06", scr=3, scrfrom="18.06", cn=21519, conf=[("21.06", "0010", 103, 0, 0, 42, 0), ("22.06", "0020", 51, 1, 3, 64, 0), ("23.06", "0020", 47, 0, 1, 58, 0), ("23.06", "0030", 4, 0, 0, 2, 0)], gr=[("24.06", 102, "5000006161")], gi=[("21.06", ST, 1236, "4900001376")]),
 Ord("1000911", F2, 40, "16.06", "18.06", "22.06", "29.06", cn=21522, opdates={"0010": "22.06", "0020": "24.06", "0030": "28.06"}, conf=[("22.06", "0010", 40, 0, 0, 16.5, 0), ("24.06", "0020", 40, 0, 0, 41, 0), ("28.06", "0030", 40, 0, 0, 41, 1)], gr=[("28.06", 40, "5000006179")],
     gi=[("22.06", ST, 720, "4900001384"), ("28.06", LO, 40, "4900001411"), ("28.06", CA, 40, "4900001413")]),
 Ord("1000912", FR, 3, "18.06", "18.06", "18.06", "22.06", cn=21526, conf=[("18.06", "0010", 3, 0, 0, 1.5, 0), ("21.06", "0020", 3, 0, 0, 4, 0)], gr=[("21.06", 3, "5000006144")], gi=[("18.06", ST, 36, "4900001368")]),
 Ord("1000913", FG, 100, "21.06", "23.06", "24.06", "28.06", cn=21529, conf=[("24.06", "0010", 50, 0, 0, 51, 1), ("25.06", "0010", 50, 0, 0, 49.5, 0)], gr=[("24.06", 50, "5000006163"), ("25.06", 50, "5000006171")],
     gi=[("24.06", FR, 100, "4900001398"), ("24.06", LO, 100, "4900001398"), ("24.06", CA, 50, "4900001401"), ("25.06", CA, 50, "4900001405")]),
 Ord("1000914", FR, 100, "21.06", "23.06", "24.06", "29.06", scr=3, cn=21531, conf=[("24.06", "0010", 103, 0, 0, 41.5, 0), ("25.06", "0020", 52, 1, 0, 63, 0), ("28.06", "0020", 49, 1, 0, 60.5, 0)], gr=[("29.06", 101, "5000006183")], gi=[("24.06", ST, 1236, "4900001399")]),
 Ord("1000916", FR, 100, "23.06", "25.06", "28.06", "01.07", scr=3, cn=21535, conf=[("28.06", "0010", 103, 0, 0, 41, 0), ("29.06", "0020", 52, 1, 0, 63, 0), ("30.06", "0020", 50, 0, 0, 60, 0)], gr=[("01.07", 102, "5000006197")], gi=[("28.06", ST, 1236, "4900001412")]),
 Ord("1000917", FG, 100, "23.06", "28.06", "29.06", "01.07", cn=21538, conf=[("29.06", "0010", 50, 0, 0, 50.5, 1), ("30.06", "0010", 50, 0, 0, 50, 0)], gr=[("29.06", 50, "5000006185"), ("30.06", 50, "5000006192")],
     gi=[("29.06", FR, 100, "4900001417"), ("29.06", LO, 100, "4900001417"), ("29.06", CA, 50, "4900001419"), ("30.06", CA, 50, "4900001424")]),
 Ord("1000918", FG, 100, "28.06", "30.06", "01.07", "05.07", cn=21541),
 Ord("1000919", FR, 100, "28.06", "30.06", "01.07", "06.07", scr=3, cn=21543)])
OLD = [("1000880", "06.05", 100, 2, 0, 98), ("1000884", "11.05", 100, 3, 0, 97), ("1000887", "18.05", 100, 4, 0, 96), ("1000891", "24.05", 100, 2, 0, 98)]   # frame orders of May: receipt day, in, scrap, rework, received
# ---- purchasing: PR, material, quantity, PR from MRP run of, PO, PO created, delivery date in the PO [(from day, date)], goods receipt (day, document)
PO = [
 ("10000411", ST, 500, "25.05", "4500001488", "27.05", [("27.05", "11.06")], ("11.06", "5000006099")), ("10000412", ST, 1000, "25.05", "4500001489", "01.06", [("01.06", "16.06"), ("04.06", "17.06"), ("07.06", "16.06")], ("16.06", "5000006121")),
 ("10000413", ST, 1500, "25.05", "4500001490", "02.06", [("02.06", "18.06")], ("18.06", "5000006135")), ("10000414", ST, 500, "25.05", "4500001491", "04.06", [("04.06", "21.06")], ("21.06", "5000006143")),
 ("10000418", LO, 300, "02.06", "4500001492", "04.06", [("04.06", "15.06")], ("15.06", "5000006114")), ("10000415", ST, 1500, "07.06pm", "4500001494", "08.06", [("08.06", "23.06")], ("23.06", "5000006157")),
 ("10000431", CA, 60, "25.05", "4500001495", "08.06", [("08.06", "16.06")], ("16.06", "5000006122")), ("10000416", ST, 1000, "07.06pm", "4500001496", "10.06", [("10.06", "25.06")], ("25.06", "5000006172")),
 ("10000432", CA, 140, "25.05", "4500001498", "11.06", [("11.06", "21.06")], ("21.06", "5000006145")),
 ("10000434", CA, 100, "25.05", "4500001500", "15.06", [("15.06", "23.06")], ("23.06", "5000006158")), ("10000417", ST, 1500, "07.06pm", "4500001501", "15.06", [("15.06", "30.06")], ("30.06", "5000006193")),
 ("10000421", LO, 300, "07.06pm", "4500001497", "18.06", [("18.06", "28.06")], ("28.06", "5000006180")), ("10000435", CA, 100, "25.05", "4500001503", "18.06", [("18.06", "28.06")], ("28.06", "5000006181"))]
PR = {(ST, D("14.06")): "10000411", (ST, D("17.06")): "10000412", (ST, D("21.06")): "10000413", (ST, D("22.06")): "10000414", (ST, D("24.06")): "10000415", (ST, D("28.06")): "10000416", (ST, D("01.07")): "10000417", (LO, D("29.06")): "10000421",
      (CA, D("17.06")): "10000431", (CA, D("22.06")): "10000432", (CA, D("24.06")): "10000434", (CA, D("29.06")): "10000435"}
PL = {}
for m, n, ds in ((FG, 38121, "16.06 21.06 24.06 28.06 01.07 05.07 08.07 12.07 15.07"), (FR, 38131, "17.06 22.06 24.06 29.06 01.07 06.07 08.07 13.07"), (F2, 38141, "29.06")):
    for i, x in enumerate(ds.split()): PL[(m, D(x))] = str(n + i)
PD_LOCK = D("07.06")           # TG-LOCK-001 changed from VB (reorder point 200, lot size FX 300) to PD on that day
SCRAP3 = D("18.06")            # assembly scrap 3 % for SF-FRAME-001 maintained on that day
TECO93 = D("07.06")
MATS = [FG, F2, F3, FR, LO, CA, ST]
ceil = lambda x: int(-(-x // 1))
def when(s): return (D(s[:5]), s.endswith("pm"))
def plno(mat, av, now):
    """number of a proposal: a converted planned order is gone, and the nightly run gives a new number when the quantity changes"""
    n = PL.get((mat, av))
    if not n or any(o.mat == mat and o.fin == av and done(o.cre, now) for o in ORD.values()): return "(new)"
    if mat == FR and (now[0] > SCRAP3 or now == (SCRAP3, True)): return "(new)"
    return n + ("/STCK*" if mat == F2 and done(D("11.06"), now) else "/STCK")
def done(d, now): return d < now[0] or (d == now[0] and now[1])
def moves(mat):
    """every goods movement of a material: day, order in the day, quantity, text, document"""
    r = [(D("25.05"), 0, OPEN[mat], "opening stock", "")]
    for p in PO:
        if p[1] == mat and p[7]: r.append((D(p[7][0]), 3 if mat == LO else 1, p[2], f"GR 101 PO {p[4]}" + (" into quality inspection, released next morning" if mat == LO else ""), p[7][1]))
    for o in ORD.values():
        if o.mat == mat: r += [(d, 1 if mat == FR else 2, q, f"GR 101 order {o.no}", c) for d, q, c in o.gr if d >= D("25.05")]
        r += [(d, 2 if mat != FG else 3, -q, f"GI 261 order {o.no}", c) for d, m, q, c in o.gi if m == mat]
    for s in SO:
        if s[3] == mat: r += [(D(d), 4, -q, f"GI 601 sales order {s[0]}", "") for d, q in s[6]]
    return sorted(r, key=lambda x: (x[0], x[1]))
def stock(mat, now): return sum(m[2] for m in moves(mat) if (m[0] == D("25.05") and m[1] == 0) or done(m[0], now))
def demand(now):
    """consumption (mode 2, 5 working days back, then 5 ahead): open PIR and open sales orders of FG"""
    p = O((d, q) for d, q in PIR)
    so = []
    for no, ent, cu, mat, q, av, dl in SO:
        if not done(D(ent), now): continue
        av = D(av); gone = sum(x for d, x in dl if done(D(d), now))
        if mat == FG:
            rest = q
            for d in [x for x in sorted(p, reverse=True) if wd(av, -5) <= x <= av] + [x for x in sorted(p) if av < x <= wd(av, 5)]:
                u = min(rest, p[d]); p[d] -= u; rest -= u
        if q - gone > 0: so.append((av, no, mat, q - gone))
    return p, so
def delivery(p, now):
    r = None
    for a, b in p[6]:
        if done(D(a), now): r = D(b)
    return r
def status(o, now):
    if o.no in ("1000893",) and done(o.teco, now): return "TECO"
    s = []
    if not (o.rel and done(o.rel, now)): return "CRTD"
    c = [x for x in o.conf if done(x[0], now)]; got = sum(q for d, q, _ in o.gr if done(d, now))
    if o.teco and done(o.teco, now): s.append("TECO")
    else: s.append("REL")
    if o.no != "1000893" and c: s.append("CNF" if len(c) == len(o.conf) else "PCNF")
    if got: s.append("DLV" if got >= o.good * (.95 if o.mat == FR else 1) else "PDLV")
    return " ".join(s)
def opdate(o, op): return D(o.opd[op]) if op in o.opd else o.start
COMPOP = {(F3, FR): "0010", (F3, LO): "0030", (F3, CA): "0030", (F2, ST): "0010", (F2, LO): "0030", (F2, CA): "0030"}
def plan(now):
    """one MRP run: {material: [elements]} ; element: date, sort, type, text, quantity, exception, reschedule date, extra"""
    res, dep = {}, defaultdict(list); pir, so = demand(now)
    for mat in MATS:
        el = []
        if mat == FG: el += [[d, 2, "IndReq", "VSF", -q, "", None, None] for d, q in pir.items() if q and (d >= now[0])]
        el += [[a, 2, "CusOrd", f"{n}/000010", -q, "", None, None] for a, n, m, q in so if m == mat]
        for o in ORD.values():
            if not done(o.cre, now) or "TECO" in status(o, now) or "DLV" in status(o, now).split(): pass
            elif o.mat == mat:
                got = sum(q for d, q, _ in o.gr if done(d, now)); lost = sum(c[3] for c in o.conf if done(c[0], now))
                q = o.total(now[0]) - (o.scr if o.total(now[0]) > o.good else 0) - got - max(0, lost - (o.scr if o.total(now[0]) > o.good else 0))
                if o.conf and all(done(c[0], now) for c in o.conf) and o.no != "1000893": q = sum(x for _, x, _ in o.gr) - got     # finally confirmed: what is still to come is the confirmed yield
                el.append([o.fin, 1, "PrdOrd", f"{o.no}/PP01/{'Rel.' if o.rel and done(o.rel, now) else 'Crtd'}", q, "07" if o.fin < now[0] else "", None, None])
            if done(o.cre, now) and "TECO" not in status(o, now) and mat in BOM[o.mat]:
                need = BOM[o.mat][mat] * o.total(now[0]) - sum(q for d, m, q, _ in o.gi if m == mat and done(d, now))
                if o.no == "1000893": need = 0      # its components were issued in full
                if need > 0: el.append([max(opdate(o, COMPOP.get((o.mat, mat), "0010")), o.start), 2, "OrdRes", o.mat + " " + o.no, -need, "", None, None])
        for p in PO:
            if p[1] == mat and done(D(p[5]), now) and not done(D(p[7][0]), now): el.append([wd(delivery(p, now), 1), 1, "POitem", f"{p[4]}/00010", p[2], "", None, delivery(p, now)])
        el += [[d, 2, "DepReq", par, -q, "", None, None] for d, par, q in dep[mat]]
        el.sort(key=lambda e: (e[0], e[1])); run = stock(mat, now); out = []; log = []
        vb = mat == LO and not (now[0] > PD_LOCK or (now[0] == PD_LOCK and now[1]))
        if not vb:
            firm = [e for e in el if e[1] == 1]; taken = set(); a = run
            days = O()
            for x in el:
                if x[1] == 2: days.setdefault(x[0], []).append(x)
            for grp in days.values():
                e = [grp[0][0], 2, grp[0][2], " + ".join(dict.fromkeys(x[3] for x in grp)), sum(x[4] for x in grp), "", None, None]
                for f in firm:
                    if id(f) not in taken and f[0] <= e[0]: a += f[4]; taken.add(id(f))
                before = a; a += e[4]
                for f in firm:
                    if a < 0 and id(f) not in taken: a += f[4]; taken.add(id(f)); f[5], f[6] = "10", e[0]
                if a < 0:
                    short = -a
                    if mat in BUY:
                        r = BUY[mat][2]; lot = 300 * ceil(short / 300) if mat == LO else ceil(short / r) * r if r else short
                        av = e[0]; dl = wd(av, -BUY[mat][1]); opn = wd(dl - timedelta(BUY[mat][0]) if work(dl - timedelta(BUY[mat][0])) else prev_work(dl - timedelta(BUY[mat][0])), -1)
                        out.append([av, 1, "PurRqs", f"{PR.get((mat, av), '(new PR)')}/00010", lot, "", None, (opn, dl)]); log.append((e, before, short, lot, opn, dl, av))
                    else:
                        extra = ceil(short * .03) if mat == FR and (now[0] > SCRAP3 or now == (SCRAP3, True)) else 0
                        lot = short; st = wd(e[0], -MAKE[mat]); out.append([e[0], 1, "PldOrd", plno(mat, e[0], now), lot, "", None, (st, e[0], extra)]); log.append((e, before, short, lot + extra, st, e[0], e[0]))
                        for c, q in BOM[mat].items(): dep[c].append((st, mat, q * (lot + extra)))
                    a += lot
                else: log.append((e, before, 0, 0, None, None, None))
        el = sorted(el + out, key=lambda e: (e[0], e[1])); res[mat] = (stock(mat, now), el, log, vb)
    return res
def show(now, only=None):
    r = plan(now); print(f"state {'end of ' if now[1] else 'morning of '}{DAY[now[0].weekday()]} {F(now[0])}")
    for m in MATS:
        if only and m != only: continue
        st, el, log, vb = r[m]; a = st; print(f"\n{m}  {NAME[m]}   MRP type {'VB, reorder point 200, FX 300' if vb else 'PD'}   ({UNIT[m]})\n{'Date':12}{'MRP element':12}{'MRP element data':30}{'Resch.':12}{'Ex':4}{'Rec./Reqd':>10}{'Available':>10}")
        print(f"{F(now[0]):12}{'Stock':12}{'':30}{'':12}{'':4}{'':>10}{a:>10,}")
        for e in el:
            a += e[4]; x = ""
            if e[2] == "PldOrd": x = f"   start {F(e[7][0])} finish {F(e[7][1])}" + (f", order quantity {e[4] + e[7][2]} with scrap {e[7][2]}" if e[7][2] else "")
            if e[2] == "PurRqs": x = f"   release {F(e[7][0])} delivery {F(e[7][1])}"
            if e[2] == "POitem": x = f"   delivery {F(e[7])}"
            print(f"{F(e[0]):12}{e[2]:12}{e[3]:30}{F(e[6]) if e[6] else '':12}{e[5]:4}{abs(e[4]):>9,}{'-' if e[4] < 0 else ' '}{abs(a):>9,}{'-' if a < 0 else ' '}{x}")
def spread(mat, qty, day, op):
    """hours per day of one operation that starts at 08:00 of day: persons x 8 h, setup by one person first"""
    o = [x for x in RT[mat] if x[0] == op][0]; p = WC[o[1]]; out = O(); h = o[4] * qty; free = 8 - o[3]; out[day] = o[3]; d = day
    while h > 1e-9:
        u = min(h, free * p); out[d] = out.get(d, 0) + u; h -= u; d = wd(d, 1); free = 8
    return out
def loads(after=False):
    """capacity requirements of the planning state of 11.06. for the operations of the weeks 24 to 26"""
    L = defaultdict(lambda: defaultdict(list))
    def put(wc, mat, name, q, day, op):
        for d, h in spread(mat, q, D(day), op).items(): L[wc][d].append((name, h))
    for name, q, b, w in (("1000905", 100, "14.06", "15.06"), ("1000908", 100, "17.06", "18.06"), ("PldOrd 38133", 100, "21.06", "22.06"), ("PldOrd 38134", 100, "24.06", "25.06"), ("PldOrd 38135", 100, "28.06", "29.06"), ("PldOrd 38136", 100, "01.07", "02.07")):
        put("BEND01", FR, f"{name} {FR}", q, b, "0010"); put("WELD01", FR, f"{name} {FR}", q, w, "0020")
    for name, q, a in (("1000903", 60, "14.06"), ("1000906", 100, "17.06"), ("PldOrd 38123", 100, "22.06"), ("PldOrd 38124", 100, "24.06"), ("PldOrd 38125", 100, "29.06"), ("PldOrd 38126", 100, "01.07")): put("ASSY01", FG, f"{name} {FG}", q, a, "0010")
    n = f"PldOrd 38141 {F2}"; put("BEND01", F2, n, 40, "22.06", "0010"); put("WELD01", F2, n, 40, "24.06" if after else "23.06", "0020"); put("ASSY01", F2, n, 40, "28.06" if after else "24.06", "0030")
    return L
def load(day, wc, after=False):
    L = loads(after)[wc]; d = D(day); d -= timedelta(d.weekday()); cap = WC[wc] * 8; T = C = 0
    print(f"{wc}  {WC[wc]} persons x 8 h = {cap} h a day   planning state 11.06.2027, {'after' if after else 'before'} levelling (earliest dates, hours spread over the working time)")
    for i in range(5):
        x = d + timedelta(i); h = sum(a for _, a in L[x]); c = cap if work(x) else 0; T += h; C += c
        print(f"  {DAY[x.weekday()]} {F(x)}  load {h:6.1f} h  capacity {c:3} h  {100 * h / c if c else 0:5.0f} %  remaining {c - h:6.1f}   " + "; ".join(f"{n} {a:g}" for n, a in L[x]))
    print(f"  week {d.isocalendar()[1]}          load {T:6.1f} h  capacity {C:3} h  {100 * T / C:5.1f} %  remaining {C - T:6.1f}")
def order(no):
    old = [x for x in OLD if x[0] == no]
    if old: return print(f"{no} {FR} {old[0][2]} PC, order of May: start {F(wd(D(old[0][1]), -3))}, basic finish and receipt {F(D(old[0][1]))}, received {old[0][5]}, scrap {old[0][3]}, TECO 23.06.2027. Nothing else of it is told.")
    o = ORD[no]; t = o.total(); print(f"{no} {o.mat} {NAME[o.mat]} {t} PC" + (f" (good {o.good} + planned scrap {o.scr}" + (f", entered {F(o.scrfrom)}" if o.scrfrom else "") + ")" if o.scr else ""))
    print(f"  created {F(o.cre)}  released {F(o.rel) if o.rel else '-'}  basic start {F(o.start)}  basic finish {F(o.fin)}" + (f"  TECO {F(o.teco)}" if o.teco else ""))
    for c, q in BOM[o.mat].items(): print(f"  component {c:16} {q * t:>6,} {UNIT[c]}   issued " + ("; ".join(f"{S(d)} {n:,} ({x})" for d, m, n, x in o.gi if m == c) or "-"))
    ops = RT[o.mat] + ([("0030", "WELD01", "Rework welds", 0, .5)] if no == "1000910" else []); H = P = 0
    for i, (op, wc, tx, su, la) in enumerate(ops):
        q = 4 if no == "1000910" and op == "0030" else t; pl = su + la * q; ac = sum(c[5] + c[6] for c in o.conf if c[1] == op); H += ac; P += pl
        print(f"  op {op} {wc:9}{tx:32} qty {q:>4}  plan setup {su:g} h + labor {la * q:g} h" + (f"   confirmation {o.cn + i}" if wc != "EXTERNAL" else ""))
        for k, c in enumerate([c for c in o.conf if c[1] == op], 1): print(f"       {DAY[c[0].weekday()]} {F(c[0])}  yield {c[2]:>3} scrap {c[3]} rework {c[4]}  labor {c[5]:g} h" + (f" + setup {c[6]:g} h" if c[6] else ""))
    print("  receipts  " + ("; ".join(f"{S(d)} {q} ({x})" for d, q, x in o.gr) or "-") + f"   total {sum(q for _, q, _ in o.gr)} of {o.good}")
    if o.conf and no != "1000893":
        m = sum(q * STD[c] for _, c, q, _ in o.gi); l = sum(c[5] * 100 + c[6] * 500 for c in o.conf); x = 7200 if no == "1000899" else 0; g = sum(q * (STD if d <= D("30.06") else NEW)[o.mat] for d, q, _ in o.gr)
        print(f"  hours plan {P:g} actual {H:g}\n  money at standard prices (receipts from 01.07.2027 on at the new prices 744.00 and 1,054.50): material {m:,.2f} + activities {l:,.2f}" + (f" + external {x:,.2f}" if x else "") + f" - receipts {g:,.2f} = balance {m + l + x - g:,.2f}")
def check():
    bad = []
    def ok(c, t):
        if not c: bad.append(t)
    for m in MATS:
        b = 0
        for d, _, q, t, _ in moves(m): b += q; ok(b >= 0, f"{m} below zero on {d}: {b} ({t})")
    for o in ORD.values():
        t = o.total(); last = RT[o.mat][-1][0]
        if not o.conf: continue
        y = sum(c[2] for c in o.conf if c[1] == last); s = sum(c[3] for c in o.conf if c[1] == last); r = sum(c[4] for c in o.conf if c[1] == last); ok(y + s + r == t, f"{o.no} last operation {y}+{s}+{r} is not {t}")
        ok(sum(q for _, q, _ in o.gr) == y + sum(c[2] for c in o.conf if c[1] == "0030" and o.no == "1000910"), f"{o.no} receipts do not equal the yield")
        for c, q in BOM[o.mat].items(): ok(sum(n for _, m, n, _ in o.gi if m == c) == q * t, f"{o.no} component {c} not issued in full")
        for d, *_ in o.conf: ok(work(d) and d >= o.rel, f"{o.no} confirmation on a day off or before release {d}")
    hrs = defaultdict(float)
    for o in ORD.values():
        for c in o.conf:
            w = [x[1] for x in RT[o.mat] if x[0] == c[1]] or ["WELD01"]; hrs[(w[0], c[0])] += c[5] + c[6]
    for (w, d), h in sorted(hrs.items()): ok(h <= WC[w] * 8 * 1.07, f"{w} {d}: {h} h is more than the crew can work")
    def prop(now, mat, av): return [e for e in plan(when(now))[mat][1] if e[2] in ("PldOrd", "PurRqs") and e[0] == D(av)]
    for no, now, scr in (("1000903", "09.06", 0), ("1000905", "09.06", 0), ("1000906", "09.06", 0), ("1000908", "09.06", 0), ("1000909", "16.06", 0), ("1000910", "16.06", 0), ("1000911", "16.06", 0), ("1000913", "21.06", 0), ("1000914", "21.06", 3), ("1000916", "23.06", 3), ("1000917", "23.06", 0), ("1000918", "28.06", 0), ("1000919", "28.06", 3)):
        o = ORD[no]; e = prop(now, o.mat, S(o.fin)); ok(len(e) == 1 and e[0][4] == o.good and e[0][7][0] == o.start and e[0][7][2] == scr, f"{no}: MRP on {now} proposes {[(x[4], x[7]) for x in e]}, the order has {o.good} start {S(o.start)}")
    e = [x for x in plan(when("17.06pm"))[FR][1] if x[2] == "PldOrd"]; ok(e and e[0][4] == 3, f"the 3 missing frames: {e[:1]}")
    for p in PO:
        if p[1] == LO and p[0] == "10000418": continue
        e = [x for x in plan((D(p[5]), False))[p[1]][1] if x[2] == "PurRqs" and x[3].startswith(p[0])]; ok(len(e) == 1 and e[0][4] == p[2], f"PR {p[0]} {p[1]} {p[2]}: MRP on the morning of {p[5]} has {[(S(x[0]), x[4], x[3]) for x in plan((D(p[5]), False))[p[1]][1] if x[2] == 'PurRqs'][:5]}")
    for s in SO: ok(sum(q for _, q in s[6]) == s[4], f"sales order {s[0]} deliveries")
    num = [c for o in ORD.values() for c in {x[2] for x in o.gr} | {x[3] for x in o.gi}] + list({p[7][1] for p in PO}); ok(len(num) - num.count("-") == len(set(num) - {"-"}), "a material document number stands twice")
    def rising(prefix):
        r = sorted({(d, c) for o in ORD.values() for d, c in [(x[0], x[2]) for x in o.gr] + [(x[0], x[3]) for x in o.gi] if c.startswith(prefix)} | {(D(p[7][0]), p[7][1]) for p in PO if p[7][1].startswith(prefix)}, key=lambda x: x[1])
        for a, b in zip(r, r[1:]): ok(a[0] <= b[0], f"document numbers do not rise with the days: {a[1]} {S(a[0])}, {b[1]} {S(b[0])}")
    rising("4900"); rising("5000")
    for a, b in zip(list(ORD.values()), list(ORD.values())[1:]): ok(a.cre <= b.cre, f"order numbers do not rise with the days: {a.no} {b.no}")
    print("\n".join("WRONG " + b for b in bad) or "all totals agree")
    return not bad
def main(a):
    if not a: return print(__doc__)
    c = a[0]
    if c == "days":
        d = D("01.04")
        while d <= D("31.08"):
            if d.weekday() == 0: print(f"week {d.isocalendar()[1]}  Mon {F(d)}  " + " ".join(S(d + timedelta(i)) + ("*" if not work(d + timedelta(i)) else "") for i in range(5)) + "  " + "; ".join(f"{S(k)} {v}" for k, v in HOL.items() if d <= k <= d + timedelta(4)))
            d += timedelta(1)
        print("* = holiday of the sample company (assumed)")
    elif c == "master":
        for m in MATS:
            x = f"in-house production {MAKE[m]} working days, lot size EX" if m in MAKE else f"planned delivery {BUY[m][0]} calendar days, GR processing {BUY[m][1]} working day, " + ("VB reorder point 200 FX 300 (PD from 07.06.2027)" if m == LO else f"lot size EX" + (", rounding value 500" if m == ST else ""))
            print(f"{m:16}{NAME[m]:32}{UNIT[m]:4}{STD[m]:>9,.2f}  {x}" + ("  BOM " + " + ".join(f"{k} {v}" for k, v in BOM[m].items()) if m in BOM else ""))
        for m, r in RT.items():
            for op, w, t, su, la in r: print(f"  routing {m:16}{op} {w:9}{t:32} setup {su:g} h per order, labor {la:g} h per piece")
        for w, p in WC.items(): print(f"  {w}: {p} persons x 8 h (08:00-17:00, break 60 min) x 100 % = {p * 8} h a day, cost center 1010")
    elif c == "demand":
        now = when(a[1]); p, so = demand(now)
        for d, q in PIR: print(f"PIR {F(d)}  planned {q}  consumed {q - p[d]:>3}  open {p[d]:>3}")
        for av, n, m, q in so: print(f"sales order {n} {m} open {q} for {F(av)}")
    elif c == "mrp":
        if not D("25.05") <= when(a[1])[0] <= D("02.07"): sys.exit("the story of this MRP runs from 25.05. to 02.07.; chapters 15 and 16 (July, August) take their figures from CANON.md")
        show(when(a[1]), a[2] if len(a) > 2 else None)
    elif c == "net":
        now = when(a[1]); m = a[2]; r = plan(now)[m]; print(f"{m} on the {'evening' if now[1] else 'morning'} of {F(now[0])}, stock {r[0]:,}")
        for e, b, sh, lot, x, y, av in r[2]: print(f"  {F(e[0])} {e[2]:7}{e[3]:26} needs {-e[4]:>6,}  available before {b:>6,}  " + (f"short {sh:>5,} -> lot {lot:>5,}  {'start' if m in MAKE else 'release'} {F(x)} {'finish' if m in MAKE else 'delivery'} {F(y)} available {F(av)}" if sh else "covered"))
    elif c == "load":
        if len(a) < 3 or a[2] not in WC: sys.exit("ledger.py load 21.06 BEND01 | WELD01 | ASSY01 [after]")
        load(a[1], a[2], "after" in a)
    elif c == "orders":
        now = (D(a[1]) if len(a) > 1 else D("30.06"), True); print(f"production orders, end of {F(now[0])}")
        for n, g, q, s, r, got in OLD: print(f"{n} {FR:16}{q:>4} PC  received {got:>3}  " + ("TECO CNF DLV" if done(D("23.06"), now) else "REL CNF DLV") + "   (order of May)")
        for o in ORD.values():
            if done(o.cre, now): print(f"{o.no} {o.mat:16}{o.total(now[0]):>4} PC  received {sum(q for d, q, _ in o.gr if done(d, now)):>3}  {status(o, now):16} start {F(o.start)} finish {F(o.fin)}")
    elif c == "order": order(a[1])
    elif c == "stock":
        b = 0
        for d, _, q, t, x in moves(a[1]): b += q; print(f"{DAY[d.weekday()]} {F(d)}  {q:>+7,}  {b:>7,}  {t}  {x}")
    elif c == "po":
        for p in PO: print(f"PR {p[0]} {p[1]:14}{p[2]:>6,} {UNIT[p[1]]}  PO {p[4]} of {F(D(p[5]))}  delivery date " + ", then ".join(f"{b} (from {x})" for x, b in p[6]) + f"  received {p[7][0]} ({p[7][1]})")
    elif c == "so":
        for s in SO: print(f"{s[0]} entered {s[1]} customer {s[2]} {s[3]:16}{s[4]:>4} PC for {s[5]}  delivered " + ", ".join(f"{d} {q}" for d, q in s[6]))
    elif c == "day":
        d = D(a[1]); print(DAY[d.weekday()], F(d))
        for m in MATS:
            for x in moves(m):
                if x[0] == d and x[1]: print(f"  {m:16}{x[2]:>+7,}  {x[3]}  {x[4]}")
        for o in ORD.values():
            for t, x in (("created", o.cre), ("released", o.rel), ("TECO", o.teco)):
                if x == d: print(f"  order {o.no} {o.mat} {t}")
            for c2 in o.conf:
                if c2[0] == d: print(f"  order {o.no} op {c2[1]} confirmed: yield {c2[2]} scrap {c2[3]} rework {c2[4]} labor {c2[5]:g} h setup {c2[6]:g} h")
        if a[1] == "15.06": print("  PK-CARTON-001 backflush of 20 fails (RM01 is empty, 60 stand in FG01 by mistake); transfer posting 311 FG01 to RM01 60 PC 4900001350, then COGI posts 20")
        for s in SO:
            if D(s[1]) == d: print(f"  sales order {s[0]} entered: {s[3]} {s[4]} PC for {s[5]}")
        for p in PO:
            if D(p[5]) == d: print(f"  PO {p[4]} created: {p[1]} {p[2]:,}")
            for x, b in p[6][1:]:
                if D(x) == d: print(f"  PO {p[4]}: delivery date changed to {b}")
    elif c == "scrap":
        I = X = 0
        for n, g, q, s, r, got in OLD: I += q; X += s; print(f"{n}  in {q}  good {got}  scrap {s}  rework {r}   {100 * s / q:.1f} %")
        o = ORD["1000905"]; I += 100; X += 3; print(f"1000905  in 100  good 97  scrap 3  rework 0   3.0 %\n   five orders up to 18.06.: in {I} scrap {X} = {100 * X / I:.1f} %")
        for n in ("1000908", "1000910", "1000912", "1000914", "1000916"):
            o = ORD[n]; t = o.total(); s = sum(c[3] for c in o.conf); r = sum(c[4] for c in o.conf); I += t; X += s; print(f"{n}  in {t}  good {t - s}  scrap {s}  rework {r}   {100 * s / t:.1f} %")
        print(f"   all ten orders: in {I} scrap {X} = {100 * X / I:.1f} %")
    elif c == "kpi":
        P = A = 0; late = n = 0
        for o in ORD.values():
            if not o.conf or o.no == "1000893": continue
            t = o.total(); pl = sum(su + la * t for _, _, _, su, la in RT[o.mat]) + (2 if o.no == "1000910" else 0); ac = sum(x[5] + x[6] for x in o.conf); last = o.gr[-1][0]; june = last <= D("30.06")
            if june: n += 1; P += pl; A += ac; late += last > o.fin
            print(f"{o.no} {o.mat:16}{t:>4} PC  basic finish {S(o.fin)}  last receipt {S(last)} {'LATE' if last > o.fin else 'on time':8} hours plan {pl:6.1f} actual {ac:6.1f} {ac - pl:+5.1f}" + ("" if june else "   (received in July: not counted below)"))
        print(f"   {n} orders received in June: {n - late} on time, {late} late; hours plan {P:g} actual {A:g} ({100 * (A / P - 1):+.1f} %)")
        print("open on 30.06.: 1000916 (confirmed, 102 frames received on 01.07.), 1000918 and 1000919 (released, not started)"); main(["scrap"])
    elif c == "outside":
        order("1000899")
        print("  external operation 0020: PR 10000398 (on creation of the order), PO 4500001471 of 28.05.2027, vendor 100050 Rayong Surface Finishing, 40 PC x 180.00 = 7,200.00\n  frames leave 01.06.2027, back 08.06.2027 (goods receipt 5000006081): Dr 5120100 7,200.00 Cr 2110900 7,200.00; costs 7,200.00 on order 1000899\n  standard cost of FG-CABINET-003: frame 700 + lock 120 + carton 30 + prepare 0.2 h 20 + coating 180 + setup 50 + assembly 100 = 1,200.00")
        print("subcontracting: PO 4500001512 of 02.07.2027, vendor 100051 Map Ta Phut Assembly, FG-CABINET-001 50 PC, fee 140.00 = 7,000.00, for sales order 12452 (50 PC, 16.07.2027)\n  components provided Thu 08.07.2027 (541, 4900001478): frames 50, locks 50, cartons 50; receipt Thu 15.07.2027 (101 + 543, 5000006241): 50 PC")
        a1 = 50 * 1054.5; b1 = 50 * 744; c1 = 50 * 123; d1 = 50 * 30; print(f"  prices from 01.07.2027: Dr 1130300 {a1:,.2f} Cr 5210200 {a1:,.2f} | Dr 5110100 {b1 + c1 + d1:,.2f} Cr 1130200 {b1:,.2f} Cr 1130400 {c1:,.2f} Cr 1130500 {d1:,.2f} | Dr 5120100 7,000.00 Cr 2110900 7,000.00\n  components {b1 + c1 + d1:,.2f} + fee 7,000.00 = {b1 + c1 + d1 + 7000:,.2f} against {a1:,.2f} at standard; own assembly per cabinet 52.50 setup + 105.00 labor = 157.50, vendor 140.00")
    elif c == "docs":
        for o in ORD.values(): print(o.no, o.mat, "confirmation", o.cn, "| GI", " ".join(sorted({x[3] for x in o.gi})), "| GR", " ".join(x[2] for x in o.gr))
        main(["po"]); main(["so"]); print("frame orders of May", " ".join(x[0] for x in OLD), "| chapter 15: PR 10000398 PO 4500001471 5000006081, PO 4500001512 4900001478 5000006241, sales order 12452 | planned orders", " ".join(sorted(PL.values())))
    elif c == "check": sys.exit(0 if check() else 1)
    else: print(__doc__)
if __name__ == "__main__": main(sys.argv[1:])
