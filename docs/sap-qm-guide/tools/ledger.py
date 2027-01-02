#!/usr/bin/env python3
"""The sample figures of this book, all fictional: quality work of the sample company, December 2026 and June to September 2027.
It keeps every inspection lot, notification, lock movement, purchase order and sample value of the story, and computes means, quality levels and scores from them.
A chapter never works out a quantity, a date, a mean or a total by hand: it takes it from here. What is not in here is said with "สมมติว่า" and has no document number.
Days until 02.07.2027 agree with docs/sap-pp-guide/tools/ledger.py ("check" compares them when that file is there).

  ledger.py days                        factory calendar: working days and holidays 12/2026 and 06-09/2027
  ledger.py lots [29.06]                every inspection lot, or only what stands on that day (add pm for the evening); lots 04 for one origin
  ledger.py lot 10000000254             one lot: source, sample, characteristics, usage decision, stock postings
  ledger.py values 10000000233 force    the single values (force, typo, rod, diag, coat, gauge): number, mean, minimum, maximum, count outside the limits
  ledger.py open 31.08                  what waits on that morning (pm = evening): lots without decision, lots with stock left (and the worklist that shows them), notifications and tasks
  ledger.py day 23.07                   everything that happens on one day
  ledger.py notif 200000053             one quality notification: header, items, causes, tasks, activities (without a number: the list)
  ledger.py stock TG-LOCK-001           stock card of a lock (or SF-FRAME-001): unrestricted, quality inspection, blocked, total
  ledger.py po                          purchase orders, receipts, returns and money
  ledger.py orders [14.07]              production orders of July and August, frames with cracks; order 1000932 for one
  ledger.py cracks                      weld cracks before and after the correction (chapter 11)
  ledger.py plans | mics | codes | sampling | setup | info | users     master data the book adds (mics = characteristics and the day each one was created)
  ledger.py deadline                    last order day of the locks for 02.08. and 04.08. (chapter 10)
  ledger.py dynmod [A,A,R,A]            quality levels: history of the real lots, or a row of made-up results from the initial stage
  ledger.py detect                      how often a sample finds a lot with 4 % bad locks (chapter 8)
  ledger.py chart                       control chart of the frame diagonal: 13 samples, limits, first signal
  ledger.py gauge                       calibration of the force gauge and the lots it had measured
  ledger.py cert                        the two certificates of 18.08. and which lot each one reads (chapter 15)
  ledger.py trace                       from the customer's two cabinets back to the frame order (chapter 14)
  ledger.py scores | figures            vendor scores by the rules of SAP | quality figures June to August for the meeting
  ledger.py chapter 10                  everything for one chapter
  ledger.py docs                        every document number the book adds
  ledger.py check                       every total and every date rule holds"""
import importlib.util, os, signal, statistics as st, sys
from collections import OrderedDict as O, defaultdict
from datetime import date, timedelta
from math import comb
signal.signal(signal.SIGPIPE, signal.SIG_DFL)   # quiet when piped into head
def D(s):
    """'15.06' is a day of 2027, '16.12.26' of 2026"""
    return date(2000 + int(s[6:8]) if len(s) > 5 else 2027, int(s[3:5]), int(s[:2]))
F = lambda d: d.strftime("%d.%m.%Y")
S = lambda d: d.strftime("%d.%m") if d.year == 2027 else d.strftime("%d.%m.%y")
DAY = ["Mon", "Tue", "Wed", "Thu", "Fri", "Sat", "Sun"]
W = lambda d: f"{DAY[d.weekday()]} {F(d)}"
HOL = {D(x): n for x, n in [("07.12.26", "Father's Day (substitute)"), ("10.12.26", "Constitution Day"), ("31.12.26", "New Year's Eve"), ("01.01", "New Year"), ("03.06", "Queen's birthday"), ("19.07", "Asalha Bucha (substitute)"), ("28.07", "King's birthday"), ("12.08", "Mother's Day")]}   # September 2027 has no holiday
LEAVE = (D("19.07"), D("23.07"))          # the planner is away in this week (PP book chapter 16): creates, releases and reads no order
work = lambda d: d.weekday() < 5 and d not in HOL
def wd(d, n):
    """n working days from d (n < 0: back)"""
    s = 1 if n > 0 else -1
    while n:
        d += timedelta(s)
        if work(d): n -= s
    return d
r2 = lambda x: int(x + .5)
FG, F2, F3, FR, LO, L2, ST, BE = "FG-CABINET-001", "FG-CABINET-002", "FG-CABINET-003", "SF-FRAME-001", "TG-LOCK-001", "TG-LOCK-002", "RM-STEEL-001", "SP-BEARING-001"
NAME = {FG: "Steel cabinet 2 doors", F2: "Steel cabinet 3 doors", F3: "Steel cabinet 2 doors, coated", FR: "Cabinet frame welded", LO: "Cabinet lock set", L2: "Cabinet lock set, 3-point", ST: "Steel sheet 1.2 mm", BE: "Bearing 6204"}
def price(mat, d):
    new = d >= D("01.07")
    return {FG: 1054.5 if new else 1000, F3: 1200, FR: 744 if new else 700, LO: 123 if new else 120, L2: 135, ST: 48 if new else 45, BE: 850}[mat]
VEND = {"100001": "Siam Steel Supply", "100002": "Eastern Sheet Steel", "100050": "Rayong Surface Finishing"}
CUST = {"200001": "Bangkok Office Mart", "200002": "Thonburi Workspace Supply", "200003": "Ratchada Interior Works", "200013": "Ratchada Interior - Bangna Site (ship-to party of 200003)"}
ORIG = {"01": "goods receipt", "03": "production order", "04": "goods receipt from production", "06": "return from customer", "10": "delivery with sales order", "14": "plant maintenance", "89": "miscellaneous, created by hand"}
# ---- single values ---------------------------------------------------------------------------------------------------------------------------
FORCE = [6.2, 6.8, 5.9, 6.4, 7.1, 6.6, 6.0, 7.8, 6.3, 6.7, 5.8, 6.5, 6.9, 7.7, 6.1, 6.4, 7.0, 6.6, 5.7, 6.8, 6.3, 7.2, 6.5, 6.0, 6.9, 6.4, 7.3, 6.2, 6.7, 6.6]   # lot 10000000233, N, limit 8.0
TYPO = (16, 6.4, 64.0)      # lock number 16: read 6.4, typed 64
DEC = [6.2, 5.8, 9.1, 6.6, 9.5]        # lot 10000000123 (trial chapter)
ROD = [18.0, 18.1, 17.9, 17.8, 18.2, 18.0, 17.2, 18.1, 17.9, 18.0, 18.3, 17.8, 18.0, 17.9, 18.1, 18.0, 17.7, 18.2, 18.0, 17.3, 17.9, 18.1, 18.0, 17.8, 18.2, 18.0, 17.9, 18.1, 17.9, 18.0]   # lot 10000000254, mm, 18.0 +/- 0.5
RODBAD = [17.2, 17.3, 17.3, 17.1, 17.4, 17.2, 17.3, 17.1, 17.4, 17.3, 17.2, 17.3]      # the 12 bad locks: 2 of the sample, 6 of Thursday, 4 of Friday
COAT = {"10000000279": [72, 78, 69, 75, 81, 74, 70, 76], "10000000284": [84, 79, 88, 82, 85, 80, 83, 87], "10000000296": [66, 58, 63, 71, 57, 64, 68, 61], "100000000021": [73, 71, 77, 75, 70, 79, 74, 72]}      # micrometre, 60 to 100
COATBAD = [58, 57, 56, 59, 55]         # the 5 thin cabinets of lot 10000000296 after all 20 were measured
DIAG = [("1000932", "29.07", 25, [2011.9, 2012.1, 2011.9, 2011.9, 2012.0]), ("1000932", "29.07", 50, [2011.4, 2012.4, 2012.3, 2012.2, 2011.9]), ("1000932", "30.07", 75, [2011.8, 2012.0, 2012.2, 2012.1, 2011.6]), ("1000932", "30.07", 100, [2012.2, 2012.2, 2011.5, 2011.4, 2012.8]),
        ("1000933", "02.08", 25, [2012.0, 2011.7, 2012.0, 2012.2, 2012.5]), ("1000933", "02.08", 50, [2012.1, 2011.6, 2012.3, 2012.4, 2012.4]), ("1000933", "03.08", 75, [2011.4, 2012.5, 2012.5, 2012.3, 2012.3]), ("1000933", "03.08", 100, [2012.3, 2012.5, 2011.9, 2012.6, 2012.1]), ("1000933", "03.08", 125, [2012.5, 2011.9, 2012.4, 2012.8, 2012.2]),
        ("1000937", "05.08", 25, [2013.0, 2012.2, 2012.5, 2012.1, 2012.8]), ("1000937", "05.08", 50, [2012.9, 2012.8, 2012.6, 2012.3, 2012.4]), ("1000937", "06.08", 75, [2012.0, 2013.1, 2012.6, 2013.1, 2012.9]), ("1000937", "06.08", 100, [2013.3, 2012.7, 2013.1, 2012.3, 2012.9])]      # mm, 2,012.0 +/- 2.0, sample of 5 every 25 frames
GAUGE = [("0010", 2.0, 2.0, 1.9), ("0020", 5.0, 5.0, 4.8), ("0030", 8.0, 7.9, 7.6), ("0040", 10.0, 9.9, 9.5)]     # reference force, reading 24.05., reading 24.08.; allowed +/- 0.2 N
LOW = .95        # the gauge showed about 5 % too little on 24.08.
# ---- master data -----------------------------------------------------------------------------------------------------------------------------
MIC = O([("LK-SURF", ("Surface appearance", "qualitative", None, None, "")), ("LK-CAM", ("Cam length", "25.0 +/- 0.2 mm", 24.8, 25.2, "mm")), ("LK-FORCE", ("Key turning force", "max 8.0 N", None, 8.0, "N")), ("LK-ROD", ("Rod throw", "18.0 +/- 0.5 mm", 17.5, 18.5, "mm")),
         ("FR-WELD", ("Weld seam, visual", "qualitative", None, None, "")), ("FR-DIAG", ("Frame diagonal", "2,012.0 +/- 2.0 mm, control chart", 2010.0, 2014.0, "mm")), ("CB-DOOR", ("Door gap", "3.0 +/- 1.0 mm", 2.0, 4.0, "mm")), ("CB-LOCK", ("Lock works", "qualitative", None, None, "")), ("CB-WELD", ("Weld seam, visual", "qualitative", None, None, "")),
         ("CT-THICK", ("Coating thickness", "60 to 100 micrometre", 60, 100, "micrometre")), ("GA-FORCE", ("Deviation from reference force", "0.0 +/- 0.2 N", -.2, .2, "N")), ("QTY-PAPR", ("Quantity and papers", "qualitative", None, None, ""))])
MADE = {"QTY-PAPR": ("30.06", "chapter 5, together with plan 44"), "FR-WELD": ("05.07", "chapter 7, the example of QS21"), "LK-ROD": ("14.07", "chapter 9"), "FR-DIAG": ("22.07", "chapter 12, with the indicator SPC characteristic"), "CT-THICK": ("27.07", "chapter 13"), "CB-DOOR": ("29.07", "chapter 13"), "CB-LOCK": ("29.07", "chapter 13"), "CB-WELD": ("29.07", "chapter 13")}      # created in 2027; all others exist since 2026
DEC_ = {"CT-THICK": 1}       # decimal places of a mean on the screens (2 everywhere else)
PLANS = [("41", "Q", LO, "goods receipt (5)", "since 2026", ["LK-SURF", "LK-CAM", "LK-FORCE"], "operation 0010 Incoming inspection; sampling procedure PCT10 until 08.07.; ZSP01 with rule Z01 in the header saved on the morning of Fri 09.07. without a change number, valid for lots created after that; assigned to the material in plant 1000 and plant 1100"),
         ("44", "Q", BE, "goods receipt (5)", "created 30.06.2027 with key date 01.03.2027, before the forgotten lot 10000000187 of 04.03.", ["QTY-PAPR"], "operation 0010; PCT10, 1 of 10"),
         ("47", "Q", L2, "goods receipt (5)", "copied from group 41 on 14.07., released 16.07.2027", ["LK-SURF", "LK-CAM", "LK-FORCE", "LK-ROD"], "operation 0010; ZSP01, rule Z01 in the header"),
         ("48", "Q", F3, "goods receipt (5)", "27.07.2027, inspection of the coating that comes back", ["CT-THICK"], "operation 0010; ZSP01, rule Z01"),
         ("49", "Q", FG, "goods receipt (5)", "29.07.2027, cabinets before the finished goods store", ["CB-DOOR", "CB-LOCK", "CB-WELD"], "operation 0010; ZSP02 (no stage change)"),
         ("51", "Q", F3, "goods issue (6)", "17.08.2027, inspection before delivery", ["CT-THICK"], "operation 0010; ZSP02"),
         ("50000011 counter 2", "N", FR, "production (1), the routing of the PP book", "characteristics added 22.07.2027 to operation 0020, inspection points every 25 PC", ["FR-WELD", "FR-DIAG"], "FR-WELD with ZSPF5, FR-DIAG with ZSPC5 and an SPC criterion for characteristic and material: one chart for all orders until somebody closes it"),
         ("equipment task list", "E", "10000482", "plant maintenance", "force gauge, every 3 months", ["GA-FORCE"], "inspection point equipment; the MIC stands four times, once for each reference force (0010 to 0040)")]
SPROC = [("PCT10", "percentage sample 10 %", "attributive, c = 0", "the old rule: 50 PC gives 5, 300 PC gives 30; the severity has no effect on it"), ("ZSP01", "sampling scheme Z1", "attributive, c = 0", "allowed relationship with rule Z01 (QDB1); stage gives the severity"), ("ZSP02", "sampling scheme Z1, fixed at normal", "attributive, c = 0", "indicator No stage change"), ("ZSPF5", "fixed sample 5", "attributive, c = 0, no control chart", "free inspection points, inspection frequency 1; for FR-WELD, a chart of measured values does not fit a qualitative characteristic"), ("ZSPC5", "fixed sample 5", "attributive, c = 0, control chart type x-bar/s", "free inspection points, inspection frequency 1; for FR-DIAG only")]
SCHEME = [(15, 2, 5, 8), (50, 3, 8, 13), (150, 5, 13, 20), (500, 13, 30, 50), (10000000000, 20, 50, 80)]      # lot size up to: reduced, normal, tightened (acceptance number 0)
STAGE = O([("T", "1 Tightened"), ("N", "2 Normal (initial stage)"), ("R", "3 Reduced")])
COL = {"R": 1, "N": 2, "T": 3}
def sample(qty, stage): return next(x[COL[stage]] for x in SCHEME if qty <= x[0])
RULE = {"T": (2, "N"), "N": (3, "R"), "R": (0, "R")}         # accepted inspections until the change, new stage; one rejection leads to T from every stage
UD = O([("A", ("Accepted", "A", 100, "to unrestricted")), ("AR", ("Accepted with restriction", "A", 90, "no proposal")), ("AS", ("Accepted after sorting", "A", 60, "no proposal")), ("R", ("Rejected, return to vendor", "R", 1, "no proposal")), ("RB", ("Rejected, keep blocked", "R", 1, "to blocked")), ("A1", ("Accepted", "A", 100, "-")), ("R1", ("Rejected", "R", 1, "-"))])      # catalog 3: code group and selected set ZUD01; A1 and R1 with follow-up action PRT are in ZUD14 for calibration, as in the Plant Maintenance book
CODES = [("before 05.07.2027", [("9 defects", "GEN", "10 Scratched or dented, 20 Wrong dimension, 30 Function not OK, 40 Part missing"), ("E defect locations", "LOCK", "10 Lock cylinder, 20 Key"), ("5 causes", "GEN", "10 Own production, 20 Incoming part of vendor, 30 Not known"), ("2 tasks", "VEND", "10 Return goods to vendor, 20 Get cause and correction, 30 Check next delivery"), ("8 activities", "VEND", "10 Phone call to vendor, 20 Vendor report received"), ("3 usage decisions", "ZUD01", "A, AR, AS, R, RB (selected set ZUD01 of plants 1000 and 1100; AS added in January 2027); ZUD14 for calibration: A1, R1")]),
         ("added 05.07.2027 (chapter 7)", [("9 defects", "LOCKDEF", "10 Hard to turn, 20 Key does not fit, 30 Scratched or dented"), ("9 defects", "FRAMEDEF", "10 Weld crack, 20 Out of square, 30 Spatter"), ("9 defects", "CABDEF", "10 Door gap out of tolerance, 20 Scratched, 30 Lock does not close, 40 Weld crack"), ("9 defects", "COATDEF", "10 Coating too thin, 20 Run or sag, 30 Scratched"), ("5 causes", "PROCESS", "10 Vendor process, 20 Welding setting, 30 Jig or clamp worn, 40 Gauge wrong, 50 Transport, 60 Old drawing used"),
          ("2 tasks", "INT", "10 Repair the part, 20 Find and remove the cause, 30 Check the effect, 40 Change the inspection, 50 Re-measure"), ("2 tasks", "CUST", "10 Answer the customer, 20 Inspect returned goods, 30 Check delivered goods, 40 Send final report"), ("8 activities", "INT", "10 Meeting, 20 Phone call, 30 Report sent")]),
         ("added 14.07.2027 (chapter 9)", [("9 defects", "LOCKDEF", "40 Rod throw out of tolerance, for the three-point lock")])]
TEXTS = [("16.12.26", "lot 10000000123", "Hard to turn, 9.1 and 9.5 N", 2, 1), ("18.01", "assembly line", "กุญแจแข็ง", 1, 1), ("22.03", "assembly line", "ไขฝืด หยอดจาระบีแล้วใช้ได้", 1, 1), ("27.04", "assembly line", "ลูกกุญแจเสียบไม่เข้า", 1, 0), ("09.06", "assembly line, order 1000899", "กุญแจแข็งตอนหมุนกลับ", 1, 1), ("18.06", "assembly line, order 1000906", "บานพับฝืด", 1, 0), ("24.06", "assembly line, order 1000913", "หมุนยาก", 2, 1)]      # all with GEN 30; last column 1 = hard to turn
SETUP = [(LO, "01", "since 2026, in plant 1000 (MM book chapter 10) and in plant 1100"), (BE, "01", "since 03/2027, without a plan until 30.06.2027"), (L2, "01", "15.07.2027"), (FR, "03", "15.07.2027; Automatic UD ticked on 16.08.2027, it reaches only lots created after that, the first is 30000000018 of 17.08."),
         (F3, "01", "27.07.2027, and on the same day entered in the external operation 0020 of the routing; only orders created after that have it"), (FG, "04", "30.07.2027, early lot creation at order release"), (FG, "89", "04.08.2027, for the lot created by hand"), (FG, "06", "10.08.2027; the company gave it the task list usage Goods receipt (5), so plan 49 is found"),
         (F3, "10", "17.08.2027; valid for every customer, so see customer control below"), (L2, "89", "24.08.2027, with 100% inspection"), (LO, "89", "25.08.2027, with 100% inspection"), ("equipment category Q", "14", "order type PM05 (Plant Maintenance book chapter 4)")]
CUSTQM = [("200013", "QV51 customer info record, customer 200013 with FG-CABINET-003: inspection before goods issue"), ("200002", "QV51 > Goto > Customer specifications: inspection by the customer, no inspection lot; so delivery 80004790 of 23.08. has no lot"), ("200003", "the same as 200002")]       # all of Tue 17.08.2027
INFO = [(ST, "100001", "created 05.07., released until 31.12.2027"), (ST, "100002", "created 05.07., released until 30.09.2027, release quantity active 1,000 KG"), (L2, "100001", "created 14.07. before the PO, released until 31.12.2027")]
KEYS = [("0001", "the key on TG-LOCK-001 in the MM book, chapter 10"), ("ZQ01", "vendor release and certificate; on RM-STEEL-001 since 02.07.2027 with certificate type Z31 Inspection certificate 3.1 (each delivery); enhanced certificate processing is ticked in Z31 and has a number range"), ("ZQ02", "vendor release and invoice block; on TG-LOCK-002 since 14.07.2027")]
USERS = [("QMUSER01", "head of QA, the reader"), ("QMUSER02", "inspector"), ("QMUSER03", "second inspector, late shift"), ("MMUSER11", "warehouse"), ("MMUSER12", "purchasing"), ("PPUSER01", "production planner"), ("PPUSER02", "shift supervisor, welding"), ("PPUSER03", "entry clerk, welding"), ("ENUSER01", "engineering"), ("MEUSER01", "maintenance and test equipment"), ("SDUSER01", "sales"), ("FIUSER01", "accounts payable")]
# ---- production orders of July to September: number, material, quantity, created, released, start; frames: crack scrap, crack rework, out of square
class Ord:
    def __init__(s, no, mat, qty, cre, rel, start, fin, wc=0, rw=0, sq=0, weld=(), gr=(), frames="", locks=(), note=""):
        s.no, s.mat, s.qty, s.cre, s.rel, s.start, s.fin, s.wc, s.rw, s.sq, s.note = no, mat, qty, D(cre), D(rel), D(start), D(fin), wc, rw, sq, note
        s.weld = [D(x) for x in weld]; s.gr = [(D(a), b, c) for a, b, c in gr]; s.frames = D(frames) if frames else None; s.locks = locks and (D(locks[0]), locks[1], locks[2], locks[3])
    good = property(lambda s: s.qty - s.wc - s.sq)
ORD = O((o.no, o) for o in [
 Ord("1000918", FG, 100, "28.06", "30.06", "01.07", "05.07", frames="02.07", locks=("02.07", LO, 100, "4900001441"), note="of the PP book; frames came on 01.07., issue on 02.07."),
 Ord("1000919", FR, 103, "28.06", "30.06", "01.07", "06.07", 3, 2, 0, ("02.07", "05.07"), [("06.07", 100, "5000006211")], note="of the PP book"),
 Ord("1000920", FR, 142, "05.07", "05.07", "05.07", "08.07", 3, 3, 1, ("06.07", "07.07"), [("08.07", 138, "5000006221")]),
 Ord("1000921", FG, 90, "05.07", "05.07", "06.07", "08.07", frames="06.07", locks=("06.07", LO, 90, "4900001459")),
 Ord("1000922", FG, 100, "07.07", "07.07", "08.07", "12.07", frames="08.07", locks=("08.07", LO, 100, "4900001481")),
 Ord("1000923", FR, 52, "07.07", "07.07", "08.07", "13.07", 1, 1, 0, ("09.07", "12.07"), [("13.07", 51, "5000006232")]),
 Ord("1000924", FG, 50, "12.07", "12.07", "13.07", "15.07", frames="13.07", locks=("13.07", LO, 50, "4900001502"), note="the other 50 of this lot are assembled by vendor 100051 (PP book chapter 15)"),
 Ord("1000925", FR, 102, "12.07", "12.07", "13.07", "16.07", 1, 4, 0, ("14.07", "15.07"), [("16.07", 101, "5000006246")], note="on Wed 14.07.: 52 welded, 1 scrapped and 3 to repair; the last crack on 15.07."),
 Ord("1000926", FR, 103, "12.07", "14.07", "15.07", "21.07", 1, 4, 1, ("16.07", "20.07"), [("21.07", 101, "5000006260")]),
 Ord("1000927", FG, 100, "12.07", "15.07", "16.07", "21.07", frames="16.07", locks=("16.07", LO, 100, "4900001523")),
 Ord("1000928", F2, 80, "12.07", "14.07", "15.07", "23.07", locks=("22.07", LO, 80, "4900001549")),
 Ord("1000929", FG, 100, "12.07", "16.07", "21.07", "23.07", frames="21.07", locks=("21.07", LO, 100, "4900001543")),
 Ord("1000930", FR, 103, "12.07", "16.07", "22.07", "27.07", 2, 2, 0, ("23.07", "26.07"), [("27.07", 101, "5000006283")], note="released early because the planner was away; lot 30000000011 without characteristics"),
 Ord("1000931", FG, 100, "12.07", "12.07", "27.07", "30.07", frames="27.07", locks=("27.07", LO, 100, "4900001574"), note="of the PP book, keeps the old lock"),
 Ord("1000932", FR, 103, "12.07", "26.07", "27.07", "02.08", 1, 2, 0, ("29.07", "30.07"), [("02.08", 102, "5000006301")], note="routing read again on 26.07. before release, so the characteristics are in the order"),
 Ord("1000933", FR, 134, "12.07", "29.07", "30.07", "04.08", 0, 1, 1, ("02.08", "03.08"), [("04.08", 133, "5000006313")], note="routing read again on 26.07.; first order welded with the corrected setting"),
 Ord("1000934", FG, 100, "12.07", "30.07", "02.08", "04.08", gr=[("02.08", 50, "5000006305"), ("03.08", 50, "5000006310")], frames="02.08", locks=("02.08", L2, 100, "4900001605"), note="of the PP book, first order with TG-LOCK-002"),
 Ord("1000935", FG, 100, "26.07", "03.08", "04.08", "06.08", gr=[("04.08", 50, "5000006316"), ("05.08", 50, "5000006320")], frames="04.08", locks=("04.08", L2, 100, "4900001620"), note="from proposal 38161"),
 Ord("1000936", F3, 30, "02.08", "03.08", "04.08", "17.08", gr=[("16.08", 20, "5000006359"), ("17.08", 10, "5000006366")], frames="04.08", locks=("16.08", LO, 30, "4900001683"), note="sales order 12468; coating PO 4500001536, out 05.08., back 13.08.; created after the inspection type went into the routing on 27.07., so the order carries it"),
 Ord("1000937", FR, 117, "02.08", "03.08", "04.08", "09.08", 0, 1, 1, ("05.08", "06.08"), [("09.08", 116, "5000006330")]),
 Ord("1000938", FR, 100, "02.08", "05.08", "06.08", "11.08", 0, 0, 1, ("09.08", "10.08"), [("11.08", 99, "5000006341")]),
 Ord("1000939", FG, 100, "04.08", "06.08", "09.08", "11.08", gr=[("09.08", 50, "-"), ("10.08", 50, "-")], frames="09.08", locks=("09.08", L2, 100, "4900001648")),
 Ord("1000940", F3, 20, "04.08", "06.08", "09.08", "20.08", gr=[("18.08", 12, "-"), ("19.08", 8, "-")], frames="09.08", locks=("18.08", LO, 20, "4900001699"), note="sales order 12474; coating PO 4500001543, out 10.08., back 17.08."),
 Ord("1000941", FR, 102, "04.08", "09.08", "10.08", "16.08", 0, 1, 0, ("11.08", "13.08"), [("16.08", 102, "-")]),
 Ord("1000942", FG, 100, "09.08", "10.08", "11.08", "16.08", gr=[("11.08", 50, "-"), ("13.08", 50, "-")], frames="11.08", locks=("11.08", L2, 100, "4900001661")),
 Ord("1000943", FR, 121, "09.08", "11.08", "13.08", "18.08", 1, 0, 0, ("16.08", "17.08"), [("18.08", 120, "-")]),
 Ord("1000945", FG, 100, "11.08", "13.08", "16.08", "18.08", gr=[("16.08", 50, "-"), ("17.08", 50, "-")], frames="16.08", locks=("16.08", L2, 100, "4900001681")),
 Ord("1000946", FR, 100, "11.08", "17.08", "18.08", "23.08", 0, 0, 1, ("19.08", "20.08"), [("23.08", 99, "-")]),
 Ord("1000947", FG, 100, "11.08", "17.08", "18.08", "20.08", gr=[("18.08", 50, "-"), ("19.08", 50, "-")], frames="18.08", locks=("18.08", L2, 100, "4900001697")),
 Ord("1000948", F3, 20, "11.08", "17.08", "18.08", "30.08", gr=[("31.08", 15, "-")], frames="18.08", locks=("30.08", LO, 15, "4900001772"), note="sales order 12483; coating PO 4500001552, out 19.08., back 26.08.; 5 cabinets go out again on 30.08."),
 Ord("1000950", FR, 101, "16.08", "19.08", "20.08", "25.08", 0, 1, 0, ("23.08", "24.08"), [("25.08", 101, "-")]),
 Ord("1000951", FG, 100, "16.08", "20.08", "23.08", "25.08", gr=[("23.08", 50, "-"), ("24.08", 50, "-")], frames="23.08", locks=("23.08", L2, 100, "4900001727")),
 Ord("1000952", FR, 100, "18.08", "24.08", "25.08", "30.08", 0, 0, 1, ("26.08", "27.08"), [("30.08", 99, "-")]),
 Ord("1000953", FG, 100, "18.08", "24.08", "25.08", "27.08", gr=[("25.08", 50, "-"), ("26.08", 50, "-")], frames="25.08", locks=("25.08", L2, 100, "4900001743")),
 Ord("1000955", FR, 101, "23.08", "26.08", "27.08", "01.09", 0, 1, 0, ("30.08", "31.08"), [("01.09", 101, "-")]),
 Ord("1000956", FG, 100, "23.08", "27.08", "30.08", "01.09", gr=[("30.08", 50, "5000006418"), ("31.08", 50, "5000006424")], frames="30.08", locks=("30.08", L2, 100, "4900001770")),
 Ord("1000958", FG, 100, "25.08", "31.08", "01.09", "03.09", gr=[("01.09", 50, "-"), ("02.09", 50, "-")], frames="01.09", locks=("01.09", L2, 100, "4900001785"))])
FRAMEPR = {"1000934": "1000932", "1000935": "1000933", "1000936": "1000933", "1000939": "1000937"}
# ---- purchase orders: PO, date, vendor, material, quantity, price, delivery date, receipts [(day, quantity, document)], note
PO = [("4500001492", "04.06", "100001", LO, 300, 120, "15.06", [("15.06", 300, "5000006114")], "of the PP book"), ("4500001499", "14.06", "100001", LO, 40, 120, "22.06", [("22.06", 40, "5000006149")], "for plant 1100, storage location FG01"), ("4500001497", "18.06", "100001", LO, 300, 120, "28.06", [("28.06", 300, "5000006180")], "of the PP book"),
      ("4500001504", "18.06", "100001", ST, 1000, 48, "02.07", [("02.07", 1000, "5000006203")], "ordered before the certificate rule"), ("4500001505", "22.06", "100001", ST, 1500, 48, "07.07", [("07.07", 1500, "5000006217")], "ordered before the certificate rule"), ("4500001509", "30.06", "100001", LO, 300, 123, "07.07", [("07.07", 300, "5000006216")], ""),
      ("4500001514", "05.07", "100002", ST, 500, 48, "20.07", [("20.07", 500, "5000006256")], "trial purchase from a vendor bought from before (MM book chapter 18); came without certificate, 500 KG went to blocked stock, certificate recorded on 22.07., then 343 to unrestricted (4900001551)"), ("4500001515", "05.07", "100001", ST, 1500, 48, "20.07", [("20.07", 1500, "5000006257")], "certificate confirmed at goods receipt"),
      ("4500001517", "12.07", "100001", LO, 300, 123, "20.07", [("20.07", 300, "5000006255")], ""), ("4500001521", "14.07", "100001", L2, 200, 135, "21.07", [("21.07", 200, "5000006262"), ("23.07", -12, "5000006271"), ("30.07", 12, "5000006297")], "PR 10000462 and 10000463 (100 each) in one item; GR-based invoice verification; 12 returned with 122 from the lot, so 12 open again, delivery date changed to 30.07. on Fri 23.07.; replacement received with 123 with reference to return delivery 5000006271"),
      ("4500001533", "30.07", "100001", L2, 200, 135, "06.08", [("06.08", 200, "5000006325")], ""), ("4500001536", "03.08", "100050", F3, 30, 180, "13.08", [("13.08", 30, "5000006351")], "coating, operation 0020 of order 1000936"), ("4500001541", "06.08", "100001", L2, 200, 135, "13.08", [("13.08", 200, "5000006350")], ""),
      ("4500001543", "06.08", "100050", F3, 20, 180, "17.08", [("17.08", 20, "5000006364")], "coating, operation 0020 of order 1000940"), ("4500001548", "13.08", "100001", L2, 200, 135, "20.08", [("20.08", 200, "5000006381")], ""), ("4500001552", "17.08", "100050", F3, 20, 180, "26.08", [("26.08", 20, "5000006404"), ("30.08", -5, "5000006415")], "coating, operation 0020 of order 1000948; 5 cabinets back to the vendor on 30.08. with 122 in MIGO with reference to 5000006404, so 5 are open again, promised for 06.09."),
      ("4500001556", "20.08", "100001", L2, 200, 135, "27.08", [("27.08", 200, "5000006410")], ""), ("4500001563", "27.08", "100001", L2, 200, 135, "03.09", [("03.09", 200, "5000006438")], "")]
OPENPO = {"4500001552": 5}         # still open at the end of the story
MVT = {"5000006297": "123"}        # receipts that are not a 101
STEEL6 = [("11.06", 500, "4500001488", "5000006099"), ("16.06", 1000, "4500001489", "5000006121"), ("18.06", 1500, "4500001490", "5000006135"), ("21.06", 500, "4500001491", "5000006143"), ("23.06", 1500, "4500001494", "5000006157"), ("25.06", 1000, "4500001496", "5000006172"), ("30.06", 1500, "4500001501", "5000006193")]
CERT = [("000000000012", "4500001515", "100001", "SS-MC-27-0715", "20.07", "20.07", "confirmed at goods receipt"), ("000000000013", "4500001514", "100002", "ES-27-4471", "20.07", "22.07", "requested at goods receipt, received two days later")]
INV = dict(miro="5105601512", fi="5100000912", ref="SS-27-0688", idate="21.07", post="22.07", po="4500001521", qty=200, due="04.08", release="31.08")
# ---- inspection lots -------------------------------------------------------------------------------------------------------------------------
class Lot:
    def __init__(s, no, mat, qty, orig, day, ref, gr="", partner="", n=0, chars=(), ud=None, post=(), stage=None, plan="", plant="1000", sloc="RM01", stock=True, res="", note="", rel=None):
        s.no, s.mat, s.qty, s.orig, s.day, s.ref, s.gr, s.partner, s.n, s.chars, s.stage, s.plan, s.plant, s.sloc, s.stock, s.note = no, mat, qty, orig, D(day), ref, gr, partner, n, chars, stage, plan, plant, sloc, stock, note
        s.ud = (D(ud[0]), ud[1], ud[2], ud[3]) if ud else None; s.post = [(D(a), b, c, q, t, x) for a, b, c, q, t, x in post]; s.res = D(res) if res else None
    def val(s): return "R" if any(c[2] > 0 for c in s.chars) else "A"
def LK(n, cam, force, top, rod=None, cb=0, fb=0, rb=0):
    """results of a lock lot: characteristic, inspected, nonconforming, mean, most critical single value"""
    return [("LK-SURF", n, 0, None, None), ("LK-CAM", n, cb, cam, None), ("LK-FORCE", n, fb, force, top)] + ([("LK-ROD", n, rb, rod, None)] if rod else [])
m = lambda v, k=2: round(sum(v) / len(v), k)
LOTS = [
 Lot("10000000119", LO, 100, "01", "14.12.26", "PO 4500001242", "", "100001", 10, LK(10, 25.01, 6.50, 7.3), ("17.12.26", "am", "A", "QMUSER01"), [("17.12.26", "am", "321", 100, "unrestricted", "-")], plan="41", res="16.12.26", note="only a line in the list of the trial chapter; decided the next morning"),
 Lot("10000000123", LO, 50, "01", "16.12.26", "PO 4500001245", "5000005690", "100001", 5, LK(5, 25.04, m(DEC), max(DEC), fb=2), ("16.12.26", "pm", "AR", "QMUSER01"), [("16.12.26", "pm", "321", 48, "unrestricted", "-"), ("16.12.26", "pm", "350", 2, "blocked", "-")], plan="41", res="16.12.26", note="all 50 turned by hand: the same 2 are hard; figures fixed by the MM book and the trial chapter; recorded in summary, no change documents"),
 Lot("10000000151", LO, 100, "01", "20.01", "", "", "100001", 10, LK(10, 25.02, 6.35, 7.1), ("20.01", "pm", "A", "QMUSER01"), [("20.01", "pm", "321", 100, "unrestricted", "-")], plan="41", res="20.01", note="closes notification 200000045 (chapter 3)"),
 Lot("10000000187", BE, 10, "01", "04.03", "", "", "", 1, [("QTY-PAPR", 1, 0, None, None)], ("02.07", "am", "A", "QMUSER01"), [("02.07", "am", "321", 10, "unrestricted", "4900001438")], plan="44", sloc="SP01", res="01.07", note="no inspection plan existed, status CRTD PREQ since March; plan created 30.06. with key date 01.03., assigned in QA02, inspected 01.07.; PCT10 gives 1 of 10"),
 Lot("10000000224", LO, 300, "01", "15.06", "PO 4500001492", "5000006114", "100001", 30, LK(30, 25.02, 6.44, 7.4), ("16.06", "am", "A", "QMUSER01"), [("16.06", "am", "321", 300, "unrestricted", "4900001353")], plan="41", res="15.06", note="chapter 1"),
 Lot("10000000229", LO, 40, "01", "22.06", "PO 4500001499", "5000006149", "100001", 4, LK(4, 25.00, 6.35, 6.9), ("23.06", "pm", "A", "QMUSER02"), [("29.06", "am", "321", 40, "unrestricted", "4900001416")], plan="41", plant="1100", sloc="FG01", res="23.06", note="decided on 23.06. but the stock was not posted until chapter 5; not in the stock card of plant 1000; the inspector took gauge 10000482 to Bang Na on 23.06."),
 Lot("10000000233", LO, 300, "01", "28.06", "PO 4500001497", "5000006180", "100001", 30, LK(30, 25.01, m(FORCE), max(FORCE)), ("29.06", "am", "A", "QMUSER01"), [("29.06", "am", "321", 300, "unrestricted", "4900001415")], plan="41", res="28.06", note="chapter 4: single values, lock 16 typed 64 instead of 6.4"),
 Lot("10000000241", LO, 300, "01", "07.07", "PO 4500001509", "5000006216", "100001", 30, LK(30, 25.03, 6.51, 7.5), ("08.07", "am", "A", "QMUSER01"), [("08.07", "am", "321", 300, "unrestricted", "4900001474")], plan="41", res="07.07", note="the third lot of 300 in plant 1000 that passes in a row, chapter 8 (the 40 PC of plant 1100 also passed and are not counted there)"),
 Lot("10000000252", LO, 300, "01", "20.07", "PO 4500001517", "5000006255", "100001", 30, LK(30, 25.01, 6.58, 7.7), ("21.07", "am", "A", "QMUSER01"), [("21.07", "am", "321", 300, "unrestricted", "4900001541")], "N", "41", res="20.07", note="first lot under rule Z01"),
 Lot("10000000254", L2, 200, "01", "21.07", "PO 4500001521", "5000006262", "100001", 30, LK(30, 25.00, 6.18, 7.2, m(ROD), rb=2), ("23.07", "pm", "AS", "QMUSER01"), [("22.07", "pm", "321", 122, "unrestricted", "4900001553"), ("23.07", "pm", "321", 66, "unrestricted", "4900001560"), ("23.07", "pm", "122", 12, "returned to vendor", "5000006271")], "N", "47", res="21.07", note="sample 2 of 30 bad; the other 170 sorted: Thu 100 (6 bad), Fri 70 (4 bad) = 188 good, 12 bad; good part posted before the decision"),
 Lot("10000000263", L2, 12, "01", "30.07", "PO 4500001521", "5000006297", "100001", 8, LK(8, 25.01, 6.22, 6.8, 18.02), ("02.08", "am", "A", "QMUSER01"), [("02.08", "am", "321", 12, "unrestricted", "4900001603")], "T", "47", res="30.07", note="replacement, received with 123 with reference to return delivery 5000006271; the SAP team has QM active for 123; tightened: 8 of 12 instead of 5"),
 Lot("10000000271", L2, 200, "01", "06.08", "PO 4500001533", "5000006325", "100001", 50, LK(50, 25.02, 6.40, 7.9, 18.01), ("09.08", "am", "A", "QMUSER01"), [("09.08", "am", "321", 200, "unrestricted", "4900001646")], "T", "47", res="06.08"),
 Lot("10000000278", L2, 200, "01", "13.08", "PO 4500001541", "5000006350", "100001", 30, LK(30, 25.01, 6.33, 7.4, 17.98), ("16.08", "am", "A", "QMUSER01"), [("16.08", "am", "321", 200, "unrestricted", "4900001679")], "N", "47", res="13.08"),
 Lot("10000000279", F3, 30, "01", "13.08", "PO 4500001536, order 1000936", "5000006351", "100050", 8, [("CT-THICK", 8, 0, m(COAT["10000000279"], 1), min(COAT["10000000279"]))], ("13.08", "pm", "A", "QMUSER01"), (), "N", "48", sloc="", stock=False, res="13.08", note="coating that comes back from an external operation: not stock relevant; these 30 cabinets go to 200013 on 18.08."),
 Lot("10000000284", F3, 20, "01", "17.08", "PO 4500001543, order 1000940", "5000006364", "100050", 8, [("CT-THICK", 8, 0, m(COAT["10000000284"], 1), min(COAT["10000000284"]))], ("17.08", "pm", "A", "QMUSER01"), (), "N", "48", sloc="", stock=False, res="17.08", note="the newest decided lot on the morning of 18.08.; its figures stand on the first, wrong certificate"),
 Lot("10000000289", L2, 200, "01", "20.08", "PO 4500001548", "5000006381", "100001", 30, LK(30, 25.00, 6.47, 7.6, 18.00), ("23.08", "am", "A", "QMUSER01"), [("23.08", "am", "321", 200, "unrestricted", "4900001725")], "N", "47", res="20.08"),
 Lot("10000000296", F3, 20, "01", "26.08", "PO 4500001552, order 1000948", "5000006404", "100050", 8, [("CT-THICK", 8, 2, m(COAT["10000000296"], 1), min(COAT["10000000296"]))], ("27.08", "pm", "R", "QMUSER01"), (), "N", "48", sloc="", stock=False, res="26.08", note="2 of 8 below 60; all 20 measured on 27.08.: 5 too thin, 15 good; the lot is not stock relevant, so code R returns nothing, the warehouse posts 122 for 5 PC in MIGO on Mon 30.08. (5000006415)"),
 Lot("10000000298", L2, 200, "01", "27.08", "PO 4500001556", "5000006410", "100001", 50, LK(50, 25.01, 6.71, 7.6, 18.01), ("30.08", "am", "A", "QMUSER01"), [("30.08", "am", "321", 200, "unrestricted", "4900001768")], "T", "47", res="27.08", note="measured with the spare gauge 10000487; tightened because the quality level was set by hand on 24.08."),
 Lot("10000000307", L2, 200, "01", "03.09", "PO 4500001563", "5000006438", "100001", 50, LK(50, 25.02, 6.66, 7.5, 17.99), ("06.09", "am", "A", "QMUSER01"), [("06.09", "am", "321", 200, "unrestricted", "4900001806")], "T", "47", res="03.09", note="spare gauge 10000487"),
 Lot("60000000004", FG, 2, "06", "11.08", "returns order 60000141, returns delivery 84000047", "4900001664", "200001", 2, [("CB-DOOR", 2, 1, 3.9, 4.6), ("CB-LOCK", 2, 0, None, None), ("CB-WELD", 2, 2, None, None)], ("13.08", "am", "RB", "QMUSER01"), (), plan="49", sloc="", stock=False, res="13.08", note="651 into blocked stock returns: the lot is not stock relevant, the warehouse posts 459 in MIGO (4900001671) after the decision; the scheme asks for 5 but only 2 came back: both inspected, valuated by hand"),
 Lot("100000000021", F3, 30, "10", "18.08", "delivery 80004781, sales order 12468", "", "200013", 8, [("CT-THICK", 8, 0, m(COAT["100000000021"], 1), min(COAT["100000000021"]))], ("18.08", "pm", "A", "QMUSER01"), (), plan="51", sloc="", stock=False, res="18.08", note="8 of the 30 cabinets on the truck; goods issue possible after the decision"),
 Lot("140000000095", "10000482", 1, "14", "24.05", "order 4000233 (PM05)", "", "", 1, [("GA-FORCE", 4, 0, None, None)], ("24.05", "pm", "A1", "QMUSER01"), (), plan="equipment task list", sloc="", stock=False, res="24.05", note="force gauge, last good calibration"),
 Lot("140000000112", "10000482", 1, "14", "24.08", "order 4000251 (PM05)", "", "", 1, [("GA-FORCE", 4, 2, None, None)], ("24.08", "pm", "R1", "QMUSER01"), (), plan="equipment task list", sloc="", stock=False, res="24.08", note="reads too low at 8 and 10 N; the inspector also valuates the equipment itself (inspection point) as rejected before the decision; status Not ready for use, cycle modification factor 1.00 to 0.67 (3 months become 2)"),
 Lot("890000000007", FG, 50, "89", "04.08", "created in QA01 for the 50 cabinets nobody inspected", "", "", 8, [("CB-DOOR", 8, 0, 3.1, 3.6), ("CB-LOCK", 8, 0, None, None), ("CB-WELD", 8, 0, None, None)], ("04.08", "pm", "A", "QMUSER01"), (), plan="49", sloc="", stock=False, res="04.08", note="created by hand, not stock relevant; the 50 cabinets stood in blocked stock meanwhile (344 on 03.08., 343 on 04.08.)"),
 Lot("890000000009", L2, 100, "89", "24.08", "created in QA01, locks in stock after the gauge failed", "", "", 100, [("LK-FORCE", 100, 0, 6.74, 7.8)], ("24.08", "pm", "A", "QMUSER01"), (), plan="47", sloc="", stock=False, res="24.08", note="all 100 measured the same evening, needed on 25.08. by order 1000953; 100% inspection: LK-FORCE valuated by hand, the other characteristics closed with Force closure and the text only force measured again"),
 Lot("890000000010", LO, 30, "89", "25.08", "created in QA01, locks in stock after the gauge failed", "", "", 30, [("LK-FORCE", 30, 1, 6.92, 8.2)], ("25.08", "pm", "AS", "QMUSER01"), (), plan="41", sloc="", stock=False, res="25.08", note="all 30 measured with the spare gauge: 1 over 8.0 N, moved to blocked with 344 by the warehouse (4900001746); closed like lot 890000000009")]
def results03(o): return [("FR-WELD", 5 * len([x for x in DIAG if x[0] == o.no]) or 20, 1 if o.no == "1000932" else 0, None, None), ("FR-DIAG", 5 * len([x for x in DIAG if x[0] == o.no]) or 20, 0, m([v for x in DIAG if x[0] == o.no for v in x[3]]) if o.no in {x[0] for x in DIAG} else None, None)]
AUTO = D("16.08")        # Automatic UD ticked for the frame: lots created after this day are decided by the job
n3, n4 = 30000000011, 40000000011
for o in ORD.values():                 # lots that an order creates at its release
    if o.mat == FR and o.rel >= D("15.07"):
        e = o.no == "1000930"; last = o.gr[-1][0]; job = o.rel > AUTO; u = None if e else (S(wd(last, 1) if job else last), "am" if job else "pm", "AR" if o.no == "1000932" else "A", "job" if job else "QMUSER01")
        LOTS.append(Lot(str(n3), FR, o.qty, "03", S(o.rel), f"order {o.no}", "", "", 0, [] if e else results03(o), u, (), plan="50000011 counter 2", sloc="", stock=False, res="" if e else S(o.weld[-1]), note="the operations come from the order, the characteristics are missing because the order was released before 22.07.; nothing to record, still without decision on 31.08.; report RQEVAI60 can close it" if e else "5 frames at every inspection point" + ("; point 1 on 29.07.: 1 of 5 frames has a weld crack, defect FRAMEDEF 10, repaired the same day" if o.no == "1000932" else "") + ("; decided by the automatic usage decision" if job else ""))); n3 += 1
    if o.mat == FG and o.rel >= D("30.07"):
        a, b = o.gr; first = o.no == "1000934"; nx = wd(b[0], 1); dn = {"1000934": ("4900001609", ""), "1000935": ("4900001624", "4900001632"), "1000956": ("4900001776", "4900001787")}.get(o.no, ("-", "-"))
        post = [("02.08", "pm", "321", 50, "unrestricted", dn[0])] if first else [(S(wd(a[0], 1)), "am", "321", 50, "unrestricted", dn[0]), (S(nx), "am", "321", 50, "unrestricted", dn[1])]
        LOTS.append(Lot(str(n4), FG, o.qty, "04", S(o.rel), f"order {o.no}", ", ".join(x[2] for x in o.gr), "", 13, [("CB-DOOR", 13 if not first else 7, 0, 3.0, 3.5), ("CB-LOCK", 13 if not first else 7, 0, None, None), ("CB-WELD", 13 if not first else 7, 0, None, None)], ("02.08", "pm", "A", "QMUSER02") if first else (S(nx), "am", "A", "QMUSER01"), post, plan="49", sloc="FG01", res="02.08" if first else S(b[0]),
                        note="decided after the first 50 cabinets: only 7 of 13 inspected, so the characteristics could not be closed, the inspector used Force closure, valuated A by hand and decided; the 50 of 03.08. went to unrestricted without inspection" if first else "stock posted each morning without a decision, decision after the last receipt")); n4 += 1
LOT = O((l.no, l) for l in LOTS)
TIGHT = D("24.08")       # quality levels of both locks set to the stage for a rejection in QDH1
# ---- notifications: task = (group code, text, user, start, planned finish, completed on, place)
NOTIF = O((n["no"], n) for n in [
 dict(no="200000045", typ="Q2", day="17.12.26", mat=LO, qty=2, partner="100001", ref="PO 4500001245, lot 10000000123", text="Lock turning force above 8.0 N", due="21.01", closed="20.01", items=["LOCK 10 Lock cylinder / GEN 30 Function not OK, 2 PC, Hard to turn, 9.1 and 9.5 N"], causes=["12.01. GEN 20 Incoming part of vendor: Spring batch too stiff"], note="chapter 3, unchanged", tasks=[("VEND 10", "Return goods to vendor", "MMUSER11", "17.12.26", "05.01", "05.01", "header"), ("VEND 20", "Get cause and correction", "MMUSER12", "17.12.26", "08.01", "12.01", "header"), ("VEND 30", "Check next delivery", "QMUSER01", "17.12.26", "21.01", "20.01", "item 1")], act=["11.01. VEND 10 Phone call to vendor", "12.01. VEND 20 Vendor report received"]),
 dict(no="200000053", typ="Q2", day="23.07", mat=L2, qty=12, partner="100001", ref="PO 4500001521, lot 10000000254", text="Rod throw below 17.5 mm", due="27.08", closed="09.08", items=["LOCKDEF 40 Rod throw out of tolerance, 12 PC, 17.1 to 17.4 mm"], causes=["29.07. PROCESS 60 Old drawing used: rods cut to the drawing of the sample"], note="chapter 10", tasks=[("VEND 10", "Return goods to vendor", "MMUSER11", "23.07", "26.07", "26.07", "header"), ("VEND 20", "Get cause and correction", "MMUSER12", "23.07", "30.07", "29.07", "header"), ("VEND 30", "Check next delivery", "QMUSER01", "23.07", "09.08", "09.08", "item 1")], act=["23.07. VEND 10 Phone call to vendor: 12 PC on 30.07.", "29.07. VEND 20 Vendor report received, SS-QA-27-019"]),
 dict(no="200000058", typ="Q2", day="27.08", mat=F3, qty=5, partner="100050", ref="PO 4500001552, lot 10000000296", text="Coating below 60 micrometre", due="01.10", closed="", items=["COATDEF 10 Coating too thin, 5 PC, 55 to 59 micrometre"], causes=[], note="chapter 17, open on 31.08.", tasks=[("VEND 10", "Send 5 cabinets back for coating", "MMUSER11", "27.08", "30.08", "30.08", "header"), ("VEND 20", "Get cause and correction", "MMUSER12", "27.08", "03.09", "", "header"), ("VEND 30", "Check next delivery", "QMUSER01", "27.08", "10.09", "", "item 1")], act=["27.08. VEND 10 Phone call to vendor: back on 06.09.", "30.08. 5 cabinets left, return delivery 5000006415"]),
 dict(no="300000011", typ="Q3", day="14.07", mat=FR, qty=4, partner="", ref="order 1000925, work center WELD01", text="Weld cracks at the frame corner", due="18.08", closed="11.08", items=["FRAMEDEF 10 Weld crack, 4 PC (1 scrapped, 3 to repair)"], causes=["30.07. PROCESS 20 Welding setting: current too low since the wire was changed, nobody checks the first frame"], note="chapter 11", tasks=[("INT 10", "Repair 3 frames and check them", "PPUSER02", "14.07", "16.07", "15.07", "header"), ("INT 20", "Find and remove the cause", "ENUSER01", "14.07", "27.07", "30.07", "item 1"), ("INT 40", "Put weld inspection into the routing", "QMUSER01", "14.07", "23.07", "22.07", "item 1"), ("INT 30", "Check the effect on 3 orders", "QMUSER01", "14.07", "13.08", "11.08", "item 1")], act=["29.07. INT 10 Weekly meeting: task 2 is two days late"]),
 dict(no="300000014", typ="Q3", day="06.08", mat=FR, qty=0, partner="", ref="order 1000937, lot 30000000014, work center WELD01", text="Frame diagonal moves to the upper limit", due="10.09", closed="16.08", items=["FRAMEDEF 20 Out of square, 0 PC, trend only"], causes=["09.08. PROCESS 30 Jig or clamp worn: clamp of jig 2"], note="end of chapter 12: all frames still inside 2,010.0 to 2,014.0", tasks=[("INT 20", "Change the clamp of jig 2", "MEUSER01", "06.08", "10.08", "09.08", "item 1"), ("INT 30", "Check the effect on the next order", "QMUSER01", "06.08", "16.08", "16.08", "item 1")], act=["09.08. INT 20 Phone call: clamp changed after the late shift"]),
 dict(no="300000017", typ="Q3", day="24.08", mat=LO, qty=0, partner="", ref="lot 140000000112, equipment 10000482", text="Force gauge reads too low", due="28.09", closed="03.09", items=["LOCKDEF 10 Hard to turn, up to 8.3 N real force behind a reading of 7.9"], causes=["24.08. PROCESS 40 Gauge wrong"], note="chapter 16, open on 31.08.", tasks=[("INT 40", "Lock the gauge away, use 10000487", "QMUSER02", "24.08", "24.08", "24.08", "header"), ("INT 20", "List the lots since 24.05.", "QMUSER01", "24.08", "25.08", "25.08", "item 1"), ("INT 50", "Re-measure locks in stock", "QMUSER02", "24.08", "26.08", "25.08", "item 1"), ("INT 30", "Judge the locks already in cabinets", "ENUSER01", "24.08", "03.09", "02.09", "item 1")], act=["02.09. INT 10 Meeting: up to 9.0 N stays usable, no recall"]),
 dict(no="100000021", typ="Q1", day="09.08", mat=FG, qty=2, partner="200001", ref="sales order 12435, delivery 80004712", text="Weld cracks on 2 cabinets after 7 weeks", due="13.09", closed="03.09", items=["CABDEF 40 Weld crack, 2 PC"], causes=["13.08. PROCESS 20 Welding setting: most likely the 2 seams of order 1000905 ground again on 16.06., known only from a confirmation text"], note="chapter 14, last task open on 31.08., finished on 02.09.", tasks=[("CUST 10", "First answer to the customer", "SDUSER01", "09.08", "11.08", "10.08", "header"), ("CUST 20", "Inspect the returned cabinets", "QMUSER02", "09.08", "13.08", "13.08", "header"), ("CUST 30", "Check the other 98 cabinets", "QMUSER01", "09.08", "20.08", "19.08", "header"), ("CUST 40", "Send the 8D report", "QMUSER01", "09.08", "20.08", "20.08", "header"), ("INT 10", "Repair one returned cabinet", "PPUSER02", "13.08", "03.09", "02.09", "item 1")], act=["19.08. CUST check at the customer: no more cracks", "20.08. INT 30 Report sent"])])
# ---- customer side ---------------------------------------------------------------------------------------------------------------------------
SO = [("12435", "01.06", "200001", "200001", FG, 100, [("21.06", 97, "80004712"), ("22.06", 3, "80004716")], "of the PP book"), ("12468", "08.07", "200003", "200013", F3, 30, [("18.08", 30, "80004781")], "PO of the customer RIW-2027-031, coating report with every delivery"), ("12474", "02.08", "200002", "200002", F3, 20, [("23.08", 20, "80004790")], ""), ("12483", "10.08", "200003", "200003", F3, 20, [], "wanted for 31.08.; 15 ready, 5 wait for the coating")]
RET = dict(order="60000141", entered="10.08", delivery="84000047", gr="11.08", qty=2, doc651="4900001664", doc459="4900001671", day459="13.08", doc555="4900001672", scrap=1, repair="02.09", doc343="4900001790")
# ---- PP book: balance of TG-LOCK-001 in plant 1000 at the end of every day with a movement --------------------------------------------------------
PPLO = O([("25.05", 290), ("02.06", 190), ("09.06", 150), ("14.06", 90), ("15.06", 390), ("17.06", 290), ("22.06", 190), ("24.06", 90), ("28.06", 350), ("29.06", 250)])
PPISS = [("02.06", 100, "GI 601 sales order 12430", ""), ("09.06", 40, "GI 261 order 1000899", "4900001321"), ("14.06", 60, "GI 261 order 1000903", "4900001340"), ("17.06", 100, "GI 261 order 1000906", "4900001358"), ("22.06", 100, "GI 261 order 1000909", "4900001382"), ("24.06", 100, "GI 261 order 1000913", "4900001398"), ("28.06", 40, "GI 261 order 1000911", "4900001411"), ("29.06", 100, "GI 261 order 1000917", "4900001417"), ("08.07", 50, "GI 541 to vendor 100051, PO 4500001512", "4900001478")]
def moves(mat):
    """every movement of a lock in plant 1000: day, order within the day, unrestricted, inspection, blocked, text, document"""
    r = [(D("25.05"), 0, 290, 0, 0, "opening stock of the PP book", "")] if mat == LO else []
    for l in LOTS:
        if l.mat != mat or l.orig != "01" or l.plant != "1000" or l.day < D("25.05"): continue
        r.append((l.day, 3, 0, l.qty, 0, f"GR {MVT.get(l.gr, '101')} {l.ref}, lot {l.no}", l.gr))
        for d, t, mv, q, w, x in l.post: r.append((d, 1 if t == "am" else 5, q if w == "unrestricted" else 0, -q, 0, f"{mv} lot {l.no}: {w}", x))
    if mat == LO: r += [(D(d), 2, -q, 0, 0, t, x) for d, q, t, x in PPISS] + [(D("25.08"), 5, -1, 0, 1, "344 to blocked, 8.2 N", "4900001746")]
    r += [(o.locks[0], 2, -o.locks[2], 0, 0, f"GI 261 order {o.no}", o.locks[3]) for o in ORD.values() if o.locks and o.locks[1] == mat]
    return sorted(r, key=lambda x: (x[0], x[1]))
def frames():
    r = [(D("01.07"), 3, 103, "stock of the PP book after the receipt of order 1000916", "")]
    for o in ORD.values():
        if o.mat == FR: r += [(d, 1, q, f"GR 101 order {o.no}", x) for d, q, x in o.gr]
        elif o.frames: r.append((o.frames, 2, -o.qty, f"GI 261 order {o.no}", ""))
    r.append((D("08.07"), 2, -50, "GI 541 to vendor 100051, PO 4500001512", "4900001478")); return sorted(r, key=lambda x: (x[0], x[1]))
def balance(mat, d, am=False): return [sum(x[i] for x in moves(mat) if x[0] < d or (x[0] == d and (not am or x[1] < 1))) for i in (2, 3, 4)]
done = lambda d, now: d < now[0] or (d == now[0] and now[1])         # now = (day, evening?): in the morning nothing of that day has happened yet
def status(l, now):
    """what the worklists show at that moment (morning or evening)"""
    if not done(l.day, now): return None
    if l.ud and done(l.ud[0], now):
        rest = openq(l, now); return ("UD " + l.ud[2] + (f", {rest} still in inspection stock" if rest else ""), rest)
    if not l.chars and l.orig == "03": return ("no characteristics, no decision", openq(l, now))
    if l.no == "10000000187" and now[0] < D("30.06"): return ("CRTD PREQ, no inspection plan", openq(l, now))
    return ("results complete, waits for the decision" if l.res and done(l.res, now) else "waits for results", openq(l, now))
def worklist(l, now):
    """which of QVM2 (stock postings) and QVM3 (usage decisions) shows the lot"""
    dec = bool(l.ud and done(l.ud[0], now)); full = bool(l.res and done(l.res, now)); q = l.stock and openq(l, now) > 0
    return ("QVM2" if q else "-") if dec else "QVM3" + (", probably QVM2 too" if q and full else "")
def openq(l, now):
    if not l.stock: return 0
    got = sum(q for d, q, _ in ORD[l.ref.split()[1]].gr if done(d, now)) if l.orig == "04" else l.qty
    if l.orig == "04" and l.no == "40000000011" and got == 100: got = 50       # the second receipt went to unrestricted
    return got - sum(q for d, t, _, q, _, _ in l.post if done(d, now))
def when(a):
    s = a[:5]; return (D(s), a.endswith("pm"))
def qlevel(results):
    """stage of each inspection and the counter after it, by rule Z01; results: list of A, R or ! (quality level tightened by hand)"""
    s, c, out = "N", 0, []
    for x in results:
        if x == "!": s, c = "T", 0; out.append(("!", s, c)); continue
        was = s
        if x == "R": s, c = "T", 0
        else:
            c += 1; k, nx = RULE[s]
            if k and c >= k: s, c = nx, 0
        out.append((was, s, c))
    return out
def dyn(mat):
    """lots of a material under the rule with the manual change of 24.08. between them"""
    r = [(l.day, l) for l in LOTS if l.mat == mat and l.orig == "01" and l.stage and l.day >= D("09.07")]
    if mat in (LO, L2): r.append((TIGHT, None))
    return sorted(r, key=lambda x: (x[0], x[1] is not None))
def chart():
    rows = [(i, a, D(b), c, v, round(sum(v) / 5, 2), st.stdev(v)) for i, (a, b, c, v) in enumerate(DIAG, 1)]
    c = sum(r[5] for r in rows[:4]) / 4; s = sum(r[6] for r in rows[:4]) / 4; w = 3 * s / (.94 * 5 ** .5); run = best = 1; sig = None
    for a, b in zip(rows, rows[1:]):
        run = run + 1 if b[5] > a[5] else 1
        if run == 7 and not sig: sig = b[0]
    return rows, c, c - w, c + w, sig, next(r[0] for r in rows if r[5] > c + w)
def scores():
    """goods receipt: average of all lots of the vendor; complaints: a score for each material, then the average of the materials"""
    end = D("31.08"); beg = end - timedelta(150); out = []
    for v, vol, mats in (("100001", 4800000, (LO, L2, ST)), ("100050", 120000, (F3,))):
        ls = [l for l in LOTS if l.partner == v and l.orig == "01" and beg <= l.day <= end and l.ud and l.ud[0] <= end]; sc = [UD[l.ud[2]][2] for l in ls]
        gr = r2(sum(sc) / len(sc)); mx = vol * .01; cm = []
        for x in mats:
            k = len([n for n in NOTIF.values() if n["typ"] == "Q2" and n["partner"] == v and n["mat"] == x and beg <= D(n["day"]) <= end]); p = (mx - 500 * k) / mx; cm.append((x, k, p, 100 if not k else r2(p * 99) + 1 if p > 0 else 1))
        co = sum(x[3] for x in cm) / len(cm); out.append((v, vol, ls, sum(sc), gr, mx, cm, co, r2((gr * 2 + co) / 3)))
    return beg, end, out
# ---- printing --------------------------------------------------------------------------------------------------------------------------------
def unit(l): return "KG" if l.mat == ST else "PC"
def showlot(l, full=True):
    print(f"{l.no}  {l.mat} {NAME.get(l.mat, 'Force gauge 0-20 N')}  {l.qty} {unit(l)}  origin {l.orig} ({ORIG[l.orig]})  created {W(l.day)}  plant {l.plant}" + (f" {l.sloc}" if l.sloc else ""))
    print(f"   source {l.ref or '- (say no number)'}" + (f"  receipt {l.gr}" + (f" (movement type {MVT[l.gr]})" if l.gr in MVT else "") if l.gr else "") + (f"  partner {l.partner} {VEND.get(l.partner) or CUST.get(l.partner, '')}" if l.partner else "") + (f"  value {l.qty * price(l.mat, l.day):,.2f}" if l.mat in NAME and l.stock else ""))
    print(f"   plan {l.plan or '-'}  sample {l.n or ('5 per inspection point' if l.chars else '-')}" + (f"  stage {STAGE[l.stage]}" if l.stage else "") + ("" if l.stock else "  not stock relevant"))
    for i, (c, n, bad, mean, top) in enumerate(l.chars, 1):
        t = MIC[c]; print(f"   00{i}0 {c:9}{t[0]:32}{t[1]:34} inspected {n:>3}  nonconforming {bad}" + (f"  mean {mean:,.{DEC_.get(c, 2)}f}" if mean is not None else "") + (f"  worst single value {top:g}" if top is not None else "") + f"  {'R' if bad else 'A'}")
    if l.ud: print(f"   usage decision {l.ud[2]} {UD[l.ud[2]][0]}, score {UD[l.ud[2]][2]}, {W(l.ud[0])} {'morning' if l.ud[1] == 'am' else 'afternoon'}, {l.ud[3]}")
    else: print("   no usage decision")
    for d, t, mv, q, w, x in l.post: print(f"   {W(d)} {t}  {mv} {q} {w}" + (f"  {x}" if x != "-" else ""))
    if l.note: print("   " + l.note)
def lots(a):
    if a and a[-1] in ORIG: return [showlot(l) for l in LOTS if l.orig == a[-1]]
    now = when(a[0]) if a else None;
    if now: print(f"{'evening' if now[1] else 'morning'} of {W(now[0])}")
    for l in sorted(LOTS, key=lambda l: (l.day, l.no)):
        s = status(l, now) if now else None
        if now and not s: continue
        print(f"{l.no:13}{l.mat:16}{l.qty:>5} PC  origin {l.orig}  {S(l.day):9}{(l.ref or '(say no number)')[:44]:45}" + (s[0] if now else (f"UD {l.ud[2]:3}{S(l.ud[0])} {l.ud[1]}" if l.ud else "no UD")))
def openlist(now):
    print(f"{'evening' if now[1] else 'morning'} of {W(now[0])}")
    for l in sorted(LOTS, key=lambda l: (l.day, l.no)):
        s = status(l, now)
        if s and (not s[0].startswith("UD") or s[1]): print(f"  lot {l.no:13}{l.mat:16}{l.qty:>5} PC plant {l.plant} origin {l.orig} since {S(l.day):6} {s[0]}" + (f"; {s[1]} PC in quality inspection = {s[1] * price(l.mat, now[0]):,.2f}" if s[1] else "") + f"  [{worklist(l, now)}]")
    for n in NOTIF.values():
        if done(D(n["day"]), now) and not (n["closed"] and done(D(n["closed"]), now)):
            print(f"  notification {n['no']} {n['typ']} {n['text']}"); [print(f"      open task {t[0]} {t[1]} ({t[2]}) planned finish {S(D(t[4]))}" + ("  OVERDUE" if D(t[4]) < now[0] else "")) for t in n["tasks"] if done(D(t[3]), now) and not (t[5] and done(D(t[5]), now))]
def notif(no):
    n = NOTIF[no]; print(f"{n['no']}  {n['typ']}  \"{n['text']}\"  {n['mat']}  complaint quantity {n['qty']}  created {W(D(n['day']))}  required finish {F(D(n['due']))}  {'completed ' + F(D(n['closed'])) if n['closed'] else 'open at the end of the story'}")
    print(f"   {n['ref']}" + (f"  partner {n['partner']} {VEND.get(n['partner']) or CUST.get(n['partner'])}" if n["partner"] else "")); [print("   item:", x) for x in n["items"]]; [print("   cause:", x) for x in n["causes"]]
    for i, t in enumerate(n["tasks"], 1): print(f"   task {i} {t[0]:8}{t[1]:38}{t[2]:10}{t[6]:8} {S(D(t[3]))} to {S(D(t[4]))}  " + (f"completed {S(D(t[5]))}" + (f"  {(D(t[5]) - D(t[4])).days} days late" if D(t[5]) > D(t[4]) else "") if t[5] else "open"))
    [print("   activity:", x) for x in n["act"]]; print("   " + n["note"])
def stock(mat):
    if mat == FR:
        b = 0
        for d, _, q, t, x in frames(): b += q; print(f"{W(d)}  {q:>+6} {b:>6}  {t}  {x}")
        return
    u = q = b = 0; print(f"{'':16}{'':>21}  unrestr.  inspection  blocked  total")
    for d, _, a, c, e, t, x in moves(mat): u += a; q += c; b += e; print(f"{W(d)}  {a:>+5} {c:>+5} {e:>+5}  {u:>8} {q:>11} {b:>8} {u + q + b:>6}  {t}  {x}")
def po():
    for p, d, v, mat, q, pr, dl, gr, note in PO:
        print(f"PO {p} of {S(D(d))}  vendor {v}  {mat:15}{q:>6,} x {pr:g} = {q * pr:>10,.2f}  delivery {S(D(dl))}  " + ", ".join(f"{a} {'GR ' + MVT.get(c, '101') if b > 0 else 'return 122'} {abs(b):,} ({c})" for a, b, c in gr) + (f", open {OPENPO[p]}" if p in OPENPO else "") + (f"\n      {note}" if note else ""))
def invoice():
    a = INV["qty"] * 135; print(f"invoice {INV['miro']} / FI {INV['fi']}, vendor invoice {INV['ref']} of {F(D(INV['idate']))}, posted {W(D(INV['post']))}: {INV['qty']} PC {a:,.2f} + VAT 7 % {a * .07:,.2f} = {a * 1.07:,.2f}, blocked with reason I because lot 10000000254 had no decision yet")
    print(f"   decision AS (valuation A) on 23.07.; terms N014, due {F(D(INV['due']))}; released in MRBR on {W(D(INV['release']))}, {(D(INV['release']) - D(INV['due'])).days} days late\n   return of 12 PC on 23.07., one day after the invoice: {12 * 135:,.2f}; the company allows 122 for GR-based items after the invoice (OMBZ)\n   replacement of 12 PC on 30.07. with 123 with reference to the return delivery 5000006271, so invoice, first receipt, return and replacement stay linked: 200 - 12 + 12 = 200 received, 200 invoiced, no credit memo")
def deadline():
    """last day to order locks: 7 calendar days of the vendor, released on the next working morning"""
    for no, day, need, have in (("1000934", "02.08", 100, "the 188 good locks cover it, 122 are free on Thu 22.07."), ("proposal 38161", "04.08", 100, "88 of the 188 are left, 12 are missing until the replacement")):
        g = wd(D(day), -1); print(f"  {no}: {need} PC TG-LOCK-002 on {W(D(day))} <- goods at the latest {W(g)} <- PO at the latest {W(g - timedelta(7))}; {have}")
def orders(now=None, only=None):
    for o in ORD.values():
        if (now and o.cre > now[0]) or (only and o.no != only): continue
        print(f"{o.no} {o.mat:16}{o.qty:>4} PC  created {S(o.cre)} released {S(o.rel)} start {S(o.start)} finish {S(o.fin)}" + (f"  welded {' and '.join(S(x) for x in o.weld)}: cracks {o.wc + o.rw} ({o.wc} scrapped, {o.rw} repaired), out of square {o.sq}, good {o.good}" if o.mat == FR else "") + (f"  locks {o.locks[1]} {o.locks[2]} on {S(o.locks[0])} ({o.locks[3]})" if o.locks else "") + ("  receipts " + ", ".join(f"{S(a)} {b}" + (f" ({c})" if c != "-" else "") for a, b, c in o.gr) if o.gr else "") + (f"\n        {o.note}" if o.note else ""))
def confirm():
    print("order 1000932, confirmation numbers 21566 (operation 0010) and 21567 (operation 0020)\n  Tue 27.07. operation 0010: yield 103\n  Thu 29.07. operation 0020: 52 welded = yield 50, scrap 1 (W010), rework 1; inspection points after 25 and 50 frames\n     the inspector saves both points with Partial confirmation: 25 + 25 = 50 go to the order; in the evening the clerk enters CO11N with 50, 1, 1 once more\n     the order shows yield 100, scrap 1, rework 1 = 102 of 103 although only 52 are welded\n     cure: in the results of both points set No confirmation, the system cancels the two confirmations made in QM; the order shows 50, 1, 1 again\n  Fri 30.07. operation 0020: 51 welded = yield 50, scrap 0, rework 1; points after 75 and 100 frames, all with No confirmation\n  total: yield 100, scrap 1, rework 2 repaired on the same day = 102 good, received Mon 02.08. (5000006301)")
def cracks():
    def line(t, os): i = sum(o.qty for o in os); k = sum(o.wc + o.rw for o in os); print(f"   {t}: {len(os)} orders, {i} frames, {k} cracks ({sum(o.wc for o in os)} scrapped, {sum(o.rw for o in os)} repaired) = {100 * k / i:.1f} %")
    print("June, from the PP book chapter 14: orders 1000905 and 1000910, 203 frames, 6 weld cracks (2 scrapped, 4 repaired) and 2 out of square = 3.0 % cracks")
    fr = [o for o in ORD.values() if o.mat == FR]
    for o in fr: print(f"{o.no}  in {o.qty:>3}  cracks {o.wc + o.rw} ({o.wc} scrapped, {o.rw} repaired)  square {o.sq}  good {o.good}  welded {S(o.weld[0])} and {S(o.weld[1])}")
    line("finished before the morning of 14.07.", fr[:3]); line("welded until 30.07. (old setting)", [o for o in fr if o.weld[1] <= D("30.07")]); line("the 3 orders of the effect check, welded 02.08. to 10.08.", fr[7:10]); line("all orders from 02.08. on", fr[7:])
def values(l, what):
    if what == "gauge" or l.startswith("14"): return gauge()
    if what == "diag": return showchart()
    V = {"10000000233": ("LK-FORCE", FORCE), "10000000123": ("LK-FORCE", DEC), "10000000254": ("LK-ROD", ROD), **{k: ("CT-THICK", v) for k, v in COAT.items()}}[l]; c, v = V
    if what == "typo": v = v[:]; v[TYPO[0] - 1] = TYPO[2]; print(f"as typed first: lock {TYPO[0]} was read {TYPO[1]} and typed {TYPO[2]:g}")
    lo, hi = MIC[c][2], MIC[c][3]; bad = [x for x in v if (hi is not None and x > hi) or (lo is not None and x < lo)]
    for i in range(0, len(v), 10): print(f"  {i + 1:>2}-{min(i + 10, len(v)):<2} " + "  ".join(f"{x:g}" if c == "CT-THICK" else f"{x:.1f}" for x in v[i:i + 10]))
    print(f"  {c} {MIC[c][1]}: {len(v)} values, mean {sum(v) / len(v):.{DEC_.get(c, 2)}f}, min {min(v):g}, max {max(v):g}, standard deviation {st.stdev(v):.2f}, outside {len(bad)}" + (f" ({', '.join(f'{x:g}' for x in bad)})" if bad else "") + f" -> {'R' if bad else 'A'}")
    if what == "rod": print("  the 12 bad locks after sorting: " + ", ".join(f"{x:.1f}" for x in RODBAD) + " mm")
    if l == "10000000296": print("  the 5 thin cabinets after all 20 were measured: " + ", ".join(map(str, COATBAD)))
def showchart():
    rows, c, lcl, ucl, sig, out = chart(); print("frame diagonal, 2,012.0 +/- 2.0 mm (2,010.0 to 2,014.0), 5 frames at every inspection point")
    for i, o, d, n, v, mean, s in rows: print(f"  {i:>2}  order {o}  {S(d)}  after {n:>3}  " + " ".join(f"{x:,.1f}" for x in v) + f"   mean {mean:,.2f}  s {s:.2f}" + ("  above the action limit" if mean > ucl else "") + ("  first signal: seven points in a row that rise (3 to 9)" if i == sig else ""))
    print(f"  limits calculated on the evening of Fri 30.07. from samples 1 to 4 (the sample company set 3 sigma; only four samples, so provisional) and not calculated again: lower {lcl:,.2f}  centre {c:,.2f}  upper {ucl:,.2f}\n  every single frame is inside the tolerance, highest {max(x for r in rows for x in r[4]):,.1f}; the company valuates by the tolerance, so every characteristic is accepted; a valuation never looks at a run of rising points, a person has to see it in the chart")
    print("  Mon 09.08. morning: QA closes the chart, then the planner releases order 1000941, whose lot gets a new chart; the clamp is changed after the late shift of that day\n  order 1000938 was released on 05.08., so its lot still belongs to the old chart (welded 09.08. and 10.08., no single values here); of order 1000941 say only that the means are back near 2,012.0")
def gauge():
    print("force gauge 0-20 N, equipment 10000482, every 3 months, allowed +/- 0.2 N; spare gauge 10000487")
    for p, r, a, b in GAUGE: print(f"  {p}  reference {r:>4} N   24.05.: {a} ({a - r:+.1f}) A    24.08.: {b} ({b - r:+.1f}) {'R' if abs(b - r) > .2001 else 'A'}")
    print(f"  a reading of 7.6 on 24.08. is a real {7.6 / LOW:.1f} N: readings above 7.6 are suspect\nlots measured with it since 24.05.:")
    t = 0
    for l in LOTS:
        f = [c for c in l.chars if c[0] == "LK-FORCE"]
        if f and l.orig == "01" and D("24.05") <= l.day <= TIGHT:
            sus = {"10000000233": 2, "10000000252": 1, "10000000271": 1}.get(l.no, 0); t += l.qty; print(f"  {l.no} {l.mat} {l.qty:>3} PC {S(l.day)}  {f[0][1]} measured, highest {f[0][4]}" + (f"  {sus} above 7.6: real about {', '.join(f'{x / LOW:.1f}' for x in ([7.7, 7.8] if sus == 2 else [f[0][4]]))} N" if sus else ""))
    u1, u2 = balance(LO, D("24.08")), balance(L2, D("24.08")); print(f"  {t} locks in 10 lots (1 of them in plant 1100); in stock of plant 1000 on 24.08.: TG-LOCK-001 {u1[0]}, TG-LOCK-002 {u2[0]}; the others are in cabinets, sold, or with vendor 100051")
def trace():
    print("Q1 100000021 <- customer 200001, sales order 12435 <- deliveries 80004712 (21.06., 97 cabinets) and 80004716 (22.06., 3 cabinets)\n  <- cabinets in FG01 between 17.06. and 22.06. came only from order 1000906 until 21.06. (receipts 17.06. 50, 18.06. 47, 22.06. 3); on 22.06. also 50 of order 1000909\n  <- frames of order 1000906: 97 of order 1000905 (issued 17.06.) and 3 issued 22.06. (stock then held 3 of 1000912 and 98 of 1000908)\n  <- order 1000905: 100 in, 97 good, 1 weld crack and 2 out of square scrapped; the only trace of 2 more seams is the text of confirmation 21508 (operation 0020, Tue 15.06.): 2 PC to re-grind on 16.06, not counted; no rework quantity, no inspection result, and it does not say which 2 frames\n  <- steel of several receipts, no batch: the link by date and quantity is a strong guess, not a proof; no serial number either")
    print(f"  return: returns order {RET['order']} entered {RET['entered']}., returns delivery {RET['delivery']}, 651 on Wed {RET['gr']}. ({RET['doc651']}) 2 PC into blocked stock returns, lot 60000000004\n  Fri {RET['day459']}.: decision RB, then the warehouse posts 459 in MIGO ({RET['doc459']}): 2 PC to blocked, 2 x 1,054.50 = 2,109.00; 555 scraps 1 PC 1,054.50 ({RET['doc555']}); the other is repaired until 02.09. and goes to unrestricted with 343 on {RET['repair']}. ({RET['doc343']})\n  at the customer: 98 cabinets checked on 19.08., no more cracks")
def cert():
    print("Tue 17.08.: inspection type 10 and plan 51 active, customer info record for ship-to party 200013, customer specifications of 200002 and 200003 without a lot, certificate recipient 200013 created with output type LQCA and dispatch time 3 (only on request), lot 10000000284 (20 cabinets of another order) decided in the afternoon\nWed 18.08. morning: delivery 80004781 created, 30 cabinets of order 1000936 -> lot 100000000021, no decision yet")
    print("  profile ZCOAT, certificate type ZTR, version 1 without Delivery in lot, simulated with the delivery: the newest lot of the material with a decision is 10000000284 -> mean 83.5, lowest 79, highest 88: another customer's cabinets\n  right figures of this coating: lot 10000000279 of 13.08., mean 74.4, lowest 69, highest 81")
    print("  header changed: Accepted lots only and Delivery in lot -> no lot is found until 100000000021 is decided\nWed 18.08. afternoon: 8 cabinets measured at the truck, mean 73.9, lowest 70, highest 79, decision A -> certificate with these figures, goods issue posted, truck leaves\n  without the indicator the certificate would now be right by chance, and wrong again with the next delivery")
def day(s):
    d = D(s); print(W(d) + ("" if work(d) else "  day off") + ("  (the planner is on leave)" if LEAVE[0] <= d <= LEAVE[1] else ""))
    for l in LOTS:
        if l.day == d: print(f"  lot {l.no} created: {l.mat} {l.qty} PC, {l.ref or 'no number'}")
        if l.res == d and l.chars: print(f"  lot {l.no} results complete: " + ", ".join(f"{c} {b}/{n}" for c, n, b, _, _ in l.chars))
        if l.ud and l.ud[0] == d: print(f"  lot {l.no} decided {l.ud[2]} in the {'morning' if l.ud[1] == 'am' else 'afternoon'}")
    for mat in (LO, L2):
        for x in moves(mat):
            if x[0] == d: print(f"  {mat}  {x[5]}  unrestricted {x[2]:+} inspection {x[3]:+} blocked {x[4]:+}  {x[6]}")
    for p in PO:
        if D(p[1]) == d: print(f"  PO {p[0]} created: {p[3]} {p[4]:,} vendor {p[2]}")
        for a, q, c in p[7]:
            if D(a) == d and p[3] not in (LO, L2): print(f"  PO {p[0]} {'received' if q > 0 else 'returned with 122'}: {p[3]} {abs(q):,} ({c})")
    for o in ORD.values():
        for t, x in (("created", o.cre), ("released", o.rel), ("starts", o.start)):
            if x == d: print(f"  order {o.no} {o.mat} {o.qty} PC {t}")
        if d in o.weld: print(f"  order {o.no} welding day {o.weld.index(d) + 1}")
        for a, q, c in o.gr:
            if a == d: print(f"  order {o.no} receipt {q} ({c})")
    for n in NOTIF.values():
        if D(n["day"]) == d: print(f"  notification {n['no']} {n['typ']} created: {n['text']}")
        for t in n["tasks"]:
            if t[5] and D(t[5]) == d: print(f"  notification {n['no']} task completed: {t[1]}")
        if n["closed"] and D(n["closed"]) == d: print(f"  notification {n['no']} completed")
    for no, _, _, sh, mat, _, dl, _ in SO: [print(f"  delivery {c} of sales order {no}: {q} {mat} to {sh}") for a, q, c in dl if D(a) == d]
def showdyn(a):
    if a:
        seq = a[0].upper().replace(" ", "").split(",")
        for i, (x, (w, s, c)) in enumerate(zip(seq, qlevel(seq)), 1): print(f"  inspection {i}: stage {STAGE[w] if w != '!' else '-'} (300 PC: {sample(300, w) if w != '!' else '-'} to inspect)  result {x}  -> next {STAGE[s]}, {c} accepted since the change")
        return
    for mat in (LO, L2, F3):
        d = dyn(mat); lv = qlevel(["!" if l is None else l.val() for _, l in d]); print(mat)
        for (day, l), (w, s, c) in zip(d, lv):
            if l is None: print(f"  24.08.2027     quality level tightened by hand in QDH1 after the gauge failed -> next {STAGE[s]}")
            else: print(f"  {F(l.day)}  {l.no}  {l.qty:>3} PC  stage {STAGE[w]:25} {sample(l.qty, w):>3} to inspect  {l.val()}  decided {S(l.ud[0])}  -> next {STAGE[s]}, {c} accepted since the change")
def detect():
    print("lot of 300 locks with 12 bad ones (4 %, like December), acceptance number 0: chance that the sample rejects the lot")
    for n in (5, 8, 13, 30, 50): print(f"  sample {n:>2}: {100 * (1 - comb(288, n) / comb(300, n)):5.1f} %")
    print(f"lot of 50 with 2 bad ones: sample 5 finds it in {100 * (1 - comb(48, 5) / comb(50, 5)):.1f} %, sample 8 in {100 * (1 - comb(48, 8) / comb(50, 8)):.1f} % of the cases")
def showscores():
    beg, end, out = scores(); print(f"evaluation {F(end)}, validity period 150 days back to {F(beg)}; annual business volume, share 1 % and 500.00 per notification are assumed values")
    for v, vol, ls, tot, gr, mx, cm, co, main_ in out:
        print(f"{v} {VEND[v]}\n  goods receipt: {len(ls)} lots, sum of quality scores {tot} / {len(ls)} = {tot / len(ls):.1f} -> {gr}\n  complaints, for each material: allowed costs {vol:,.2f} x 1 % = {mx:,.2f}")
        for x, k, p, c in cm: print(f"     {x:15} " + (f"{k} notification x 500.00; ({mx:,.0f} - {500 * k}) / {mx:,.0f} = {100 * p:.2f} % of 99 = {p * 99:.1f} -> {r2(p * 99)} + 1 = {c}" if k else f"no notification = {c}"))
        print(f"     average of the materials {co:.2f} -> {r2(co)}\n  quality (weights 2 and 1, no audit): ({gr} x 2 + {r2(co)}) / 3 = {(gr * 2 + r2(co)) / 3:.1f} -> {main_}")
def figures():
    beg, end = D("01.06"), D("31.08"); ls = [l for l in LOTS if beg <= l.day <= end]; print("lots created from 01.06. to 31.08.2027")
    for v in ("100001", "100050"):
        x = [l for l in ls if l.partner == v and l.orig == "01"]; q = sum(l.qty for l in x); bad = {"100001": 12, "100050": 5}[v]; r = [l for l in x if l.val() == "R"]
        print(f"  vendor {v}: {len(x)} lots, {q:,} PC, {len(r)} lot rejected in the inspection, {bad} PC defective after sorting = {100 * bad / q:.1f} %, 1 complaint")
    c = defaultdict(lambda: [0, 0, 0, 0])
    print("  by characteristic, lots with complete results, without customer returns, calibration and lots created by hand")
    for l in ls:
        if l.orig not in ("06", "14", "89") and l.res and l.res <= end:
            for k, n, bad, _, _ in l.chars: c[k][0] += 1; c[k][1] += bool(bad); c[k][2] += n; c[k][3] += bad
    for k, (a, b, n, bad) in c.items(): print(f"  {k:9}{MIC[k][0]:24} in {a:>2} lots, rejected in {b}, {bad} of {n} units")
    fr = [o for o in ORD.values() if o.mat == FR and o.weld[1] <= end]; print(f"  frames welded from 02.07. to 31.08.: {sum(o.qty for o in fr):,}, weld cracks {sum(o.wc + o.rw for o in fr)}, out of square {sum(o.sq for o in fr)}"); openlist((end, False))
def docs():
    print("inspection lots", ", ".join(l.no for l in LOTS)); print("notifications", ", ".join(NOTIF)); print("purchase orders", ", ".join(p[0] for p in PO if p[8] != "of the PP book"), "| PR 10000462, 10000463")
    print("production orders", ", ".join(o.no for o in ORD.values() if o.no not in ("1000918", "1000919", "1000931", "1000934")), "| confirmations 21566, 21567"); print("material documents", ", ".join(sorted(x for x, _, own in numbers() if own)))
    print(f"sales orders {', '.join(s[0] for s in SO[1:])} | deliveries {', '.join(x[2] for s in SO for x in s[6])} | returns order {RET['order']}, returns delivery {RET['delivery']} | invoice {INV['miro']}, FI {INV['fi']}, vendor invoice {INV['ref']} | certificates in procurement " + ", ".join(c[0] + " (" + c[3] + ")" for c in CERT))
    print("equipment 10000482, 10000487 | maintenance orders 4000233, 4000251 | vendor report SS-QA-27-019 | customer PO RIW-2027-031")
def numbers():
    """(document, day, new in this book) for every material document"""
    r = [(l.gr, l.day, True) for l in LOTS if l.gr and "," not in l.gr and l.orig != "04"] + [(x, d, True) for l in LOTS for d, _, _, _, _, x in l.post if x not in ("-", "")]
    r += [(c, D(a), True) for p in PO for a, _, c in p[7]] + [(c, d, True) for o in ORD.values() for d, _, c in o.gr if c != "-"] + [(o.locks[3], o.locks[0], True) for o in ORD.values() if o.locks]
    r += [("4900001551", D("22.07"), True), ("4900001746", D("25.08"), True), ("4900001613", D("03.08"), True), ("4900001622", D("04.08"), True), (RET["doc459"], D("13.08"), True), (RET["doc555"], D("13.08"), True), (RET["doc343"], D("02.09"), True)]
    old = {"5000006114", "5000006180", "5000005690"}; u = {(a, b) for a, b, _ in r}; return [(a, b, a not in old) for a, b in sorted(u)]
def pp():
    f = os.path.join(os.path.dirname(os.path.abspath(__file__)), "..", "..", "sap-pp-guide", "tools", "ledger.py")
    if not os.path.exists(f): return None
    s = importlib.util.spec_from_file_location("ppledger", f); x = importlib.util.module_from_spec(s); s.loader.exec_module(x); return x
def check():
    bad = []
    def ok(c, t):
        if not c: bad.append(t)
    for l in LOTS:                                                   # lots
        for d in [l.day, l.res, l.ud and l.ud[0]] + [x[0] for x in l.post]: ok(d is None or work(d), f"lot {l.no}: {d} is a day off")
        ok(not (l.res and l.ud) or l.res <= l.ud[0], f"lot {l.no}: decided before the results"); ok(not l.res or l.res >= l.day or l.orig == "04", f"lot {l.no}: results before the lot")
        if l.stock: ok(sum(x[3] for x in l.post) == (50 if l.no == "40000000011" else l.qty), f"lot {l.no}: postings {sum(x[3] for x in l.post)} of {l.qty}")
        else: ok(not l.post, f"lot {l.no} is not stock relevant but has postings")
        if l.orig == "01" and l.mat in (LO, BE) and l.day < D("09.07"): ok(l.n == l.qty // 10, f"lot {l.no}: sample is not 10 %")
        if l.stage: ok(l.n == sample(l.qty, l.stage), f"lot {l.no}: sample {l.n}, the scheme gives {sample(l.qty, l.stage)}")
        if l.orig in ("04", "10"): ok(l.n == sample(l.qty, "N"), f"lot {l.no}: sample")
        for c, n, *_ in l.chars: ok(n == l.n or l.orig in ("03", "14") or l.no == "40000000011", f"lot {l.no} {c}: {n} inspected, sample {l.n}")      # 40000000011 was closed by force after 7 of 13
        for c, *_ in l.chars: ok(c not in MADE or (l.res or l.day) >= D(MADE[c][0]), f"lot {l.no}: {c} did not exist yet")
        for c, n, b, mean, top in l.chars:
            lo, hi = MIC[c][2], MIC[c][3]; ok(b <= n, f"lot {l.no} {c}")
            if top is not None and c != "CB-DOOR": ok((b > 0) == ((hi is not None and top > hi) or (lo is not None and top < lo)), f"lot {l.no} {c}: worst value {top} and {b} nonconforming")
        if l.ud and l.val() == "R": ok(l.ud[2] != "A", f"lot {l.no}: rejected characteristic but code A")
    for o in {l.orig for l in LOTS}:
        x = [(l.no, l.day) for l in LOTS if l.orig == o]; x.sort(key=lambda a: int(a[0]))
        for a, b in zip(x, x[1:]): ok(a[1] <= b[1], f"lot numbers do not rise with the days: {a} {b}")
    L = LOT; ok(len(LOT) == len(LOTS), "a lot number stands twice")
    def cnt(v, c): lo, hi = MIC[c][2], MIC[c][3]; return sum((hi is not None and x > hi) or (lo is not None and x < lo) for x in v)
    for no, c, v in (("10000000233", "LK-FORCE", FORCE), ("10000000123", "LK-FORCE", DEC), ("10000000254", "LK-ROD", ROD)) + tuple((k, "CT-THICK", v) for k, v in COAT.items()):      # single values
        r = next(x for x in L[no].chars if x[0] == c); ok(len(v) == r[1] and cnt(v, c) == r[2], f"values of {no}: {len(v)} values, {cnt(v, c)} outside"); ok(abs(r[3] - sum(v) / len(v)) < .051, f"mean of {no}")
    ok(m(DEC) == 7.44, "December mean"); ok(FORCE[TYPO[0] - 1] == TYPO[1], "the typo is not at that lock"); ok(len(RODBAD) == 12 and cnt(RODBAD, "LK-ROD") == 12 and sorted(x for x in ROD if x < 17.5) == [17.2, 17.3], "the 12 bad rods"); ok(len(COATBAD) == 5 and cnt(COATBAD, "CT-THICK") == 5, "thin cabinets")
    ok(122 + 66 == 188 and 28 + 94 == 122 and 2 + 6 + 4 == 12 and 30 + 100 + 70 == 200, "sorting of lot 10000000254")
    for mat in (LO, L2, F3):                                          # quality levels
        d = dyn(mat)
        for (day, l), (w, s, c) in zip(d, qlevel(["!" if l is None else l.val() for _, l in d])): ok(l is None or l.stage == w, f"stage of {l and l.no}: rule gives {w}")
        ls = [l for _, l in d if l]
        for a, b in zip(ls, ls[1:]): ok(a.ud[0] <= b.day, f"lot {b.no} was created before {a.no} was decided")
    for mat in (LO, L2):                                              # stock cards
        u = q = b = 0
        for d, _, a, c, e, t, x in moves(mat): u += a; q += c; b += e; ok(u >= 0 and q >= 0 and b >= 0 and work(d), f"{mat} on {d}: {u} {q} {b} ({t})")
    for s, v in PPLO.items(): ok(sum(balance(LO, D(s))) == v, f"TG-LOCK-001 on {s}: {sum(balance(LO, D(s)))}, the PP book has {v}")
    ok(balance(LO, D("27.07"), True)[0] == 180 and balance(LO, D("02.08"))[0] == 80, "180 before 27.07. and 80 on 02.08."); ok(balance(L2, D("02.08"))[0] == 100 and balance(L2, D("04.08"))[0] == 0, "TG-LOCK-002 covers 1000934 and 38161"); ok(balance(L2, D("23.07"))[0] == 188, "188 good locks")
    b = 0
    for d, _, q, t, _ in frames(): b += q; ok(b >= 0 and work(d), f"frames on {d}: {b} ({t})")
    for p, d, v, mat, q, pr, dl, gr, note in PO:                      # purchase orders
        ok(sum(x[1] for x in gr) + OPENPO.get(p, 0) == q, f"PO {p} received {sum(x[1] for x in gr)} of {q}"); ok(D(d) < D(gr[0][0]) and work(D(d)) and work(D(dl)) and D(gr[0][0]) == D(dl), f"PO {p} dates")
        if mat in (LO, L2): ok((D(dl) - D(d)).days >= 7, f"PO {p}: locks need 7 days"); ok(pr == (price(mat, D(dl))), f"PO {p} price"); ok(any(l.gr == gr[0][2] and l.qty == gr[0][1] for l in LOTS), f"PO {p} has no lot")
    ok(D("23.07") + timedelta(7) == D("30.07"), "replacement in 7 days"); ok(sum(x[1] for x in STEEL6) == 7500 and len(STEEL6) == 7, "steel of June"); ok(D(INV["idate"]) + timedelta(14) == D(INV["due"]), "due date of the invoice"); ok(D(INV["post"]) < L["10000000254"].ud[0], "the invoice must come before the decision")
    for o in ORD.values():                                            # production
        ok(o.cre <= o.rel <= o.start and work(o.start) and work(o.fin) and work(o.rel) and work(o.cre), f"order {o.no} dates"); ok(o.fin == wd(o.start, {FR: 3, FG: 2, F2: 5, F3: 8}[o.mat]), f"order {o.no}: finish {o.fin}, rule {wd(o.start, {FR: 3, FG: 2, F2: 5, F3: 8}[o.mat])}")
        ok(not any(LEAVE[0] <= x <= LEAVE[1] for x in (o.cre, o.rel)), f"order {o.no}: the planner is on leave")
        if o.mat == F3: ok(o.cre > D("27.07"), f"order {o.no} was created before the inspection type stood in the routing, so the coating gets no lot")
        if o.mat == FR: ok(sum(x[1] for x in o.gr) == o.good and o.gr[0][0] == o.fin and o.weld == [wd(o.start, 1), wd(o.start, 2)], f"order {o.no} receipt or welding days")
        elif o.gr: ok(sum(x[1] for x in o.gr) in (o.qty, 15) and all(work(x[0]) for x in o.gr), f"order {o.no} receipts")
    for a, b in zip(list(ORD.values()), list(ORD.values())[1:]): ok(a.cre <= b.cre and a.no < b.no, f"order numbers {a.no} {b.no}")
    ok({x[0] for x in DIAG} == {"1000932", "1000933", "1000937"} and all(D(d) in ORD[o].weld and n <= ORD[o].qty for o, d, n, _ in DIAG), "inspection points do not fit the orders")
    rows, c, lcl, ucl, sig, out = chart(); ok(all(2010 <= x <= 2014 for r in rows for x in r[4]), "a frame outside the tolerance"); ok(sig == 9 and out == 10, f"chart signals {sig} {out}")
    ok([p for p, r, a, b in GAUGE if abs(a - r) > .2001] == [] and [p for p, r, a, b in GAUGE if abs(b - r) > .2001] == ["0030", "0040"], "gauge"); ok([x for x in FORCE if x > 7.6] == [7.8, 7.7], "suspect readings"); ok(f"{LOT['10000000271'].chars[2][4] / LOW:.1f}" == "8.3" and "8.3 N real force behind a reading of 7.9" in NOTIF["300000017"]["items"][0], "highest real force in the notification")
    for g, _, _, _, since, ch, _ in PLANS: ok(all(c in MIC for c in ch), f"plan {g}")
    for d, c in (("30.06", PLANS[1][5]), ("14.07", PLANS[2][5]), ("27.07", PLANS[3][5]), ("29.07", PLANS[4][5]), ("17.08", PLANS[5][5]), ("22.07", PLANS[6][5])): ok(all(x not in MADE or D(MADE[x][0]) <= D(d) for x in c), f"plan of {d} uses a characteristic that did not exist")
    for l in LOTS: ok(l.orig != "89" or any(a == l.mat and b == "89" and D(c[:5]) <= l.day for a, b, c in SETUP), f"lot {l.no}: inspection type 89 is not active")
    for n in NOTIF.values():                                          # notifications
        ok((D(n["due"]) - D(n["day"])).days == 35, f"{n['no']}: priority 2 gives 5 weeks"); ok(work(D(n["day"])) and (not n["closed"] or (work(D(n["closed"])) and all(t[5] and D(t[5]) <= D(n["closed"]) for t in n["tasks"]))), f"{n['no']} closed with open tasks")
        for t in n["tasks"]: ok(work(D(t[4])) and D(t[3]) <= D(t[4]) <= D(n["due"]) and (not t[5] or work(D(t[5]))), f"{n['no']} task {t[1]}"); ok(t[2] in dict(USERS), f"{n['no']} user {t[2]}")
    ok([n["no"] for n in NOTIF.values() if D(n["day"]) <= D("31.08") and (not n["closed"] or D(n["closed"]) > D("31.08"))] == ["200000058", "300000017", "100000021"], "open notifications on 31.08.")
    x = [(a[4], [y[3] for y in a[6]], r2(a[7]), a[8]) for a in scores()[2]]; ok(x == [(96, [100, 99, 100], 100, 97), (67, [59], 59, 64)] and all(a[8] == r2((a[4] * 2 + r2(a[7])) / 3) for a in scores()[2]), f"scores {x}")
    nn = numbers(); ok(len({a for a, _, _ in nn}) == len(nn), "a material document stands for two days")
    for p in ("4900", "5000"):
        y = [(a, d) for a, d, _ in nn if a.startswith(p)]
        for a, b in zip(y, y[1:]): ok(a[1] <= b[1], f"document numbers do not rise with the days: {a} {b}")
    for s in SO: ok(all(work(D(x[0])) for x in s[6]), f"delivery of {s[0]}")
    M = pp()
    if M:                                                             # the PP book next door
        day = D("25.05")
        while day <= D("01.07"): ok(sum(balance(LO, day)) == M.stock(M.LO, (day, True)), f"TG-LOCK-001 on {day} differs from the PP ledger"); day += timedelta(1)
        used = {x[2]: x[0] for o in M.ORD.values() for x in o.gr} | {x[3]: x[0] for o in M.ORD.values() for x in o.gi} | {p[7][1]: M.D(p[7][0]) for p in M.PO}
        for a, d, own in nn: ok(not own or a not in used, f"{a} is a document of the PP book")
        for p in ("4900", "5000"):
            y = sorted([(a, d) for a, d, _ in nn if a.startswith(p) and d.year == 2027 and a not in used] + [(a, d) for a, d in used.items() if a.startswith(p)])
            for a, b in zip(y, y[1:]): ok(a[1] <= b[1], f"against the PP book the numbers do not rise: {a} {b}")
        ok(all(M.HOL.get(k) == v for k, v in HOL.items() if D("01.06") <= k <= D("31.08")) and all(k in HOL for k in M.HOL if k >= D("01.06")), "holidays differ from the PP ledger")
    print("\n".join("WRONG " + b for b in bad) or "every total and every date holds" + ("" if M else " (PP ledger not found, not compared)")); return not bad
CH = {0: [["users"], ["days"]], 1: [["lot", "10000000224"], ["day", "15.06"], ["day", "16.06"], ["day", "17.06"], ["lots", "15.06pm"], ["stock", LO]], 2: [["lot", "10000000123"], ["values", "10000000123", "force"], ["lot", "10000000119"]], 3: [["notif", "200000045"], ["lot", "10000000151"]], 4: [["lot", "10000000233"], ["values", "10000000233", "force"], ["values", "10000000233", "typo"]],
      5: [["open", "29.06"], ["lot", "10000000187"], ["lot", "10000000229"], ["lot", "10000000233"]], 6: [["steel"], ["info"]], 7: [["texts"], ["codes"], ["mics"], ["plans"]], 8: [["sampling"], ["detect"], ["dynmod"], ["dynmod", "A,A,A,A,R,A,A"]], 9: [["mics"], ["plans"], ["setup"], ["info"]],
      10: [["lot", "10000000254"], ["values", "10000000254", "rod"], ["lot", "10000000263"], ["notif", "200000053"], ["stock", L2], ["orders1", "1000934"], ["orders1", "1000935"], ["deadline"], ["invoice"]], 11: [["cracks"], ["notif", "300000011"]], 12: [["sampling"], ["lot", "30000000011"], ["lot", "30000000012"], ["confirm"], ["chart"], ["notif", "300000014"]],
      13: [["orders1", "1000934"], ["lot", "40000000011"], ["lot", "890000000007"], ["lot", "40000000012"], ["lot", "10000000279"], ["fgstock"]], 14: [["notif", "100000021"], ["trace"], ["lot", "60000000004"]], 15: [["cert"], ["info"], ["so"], ["lot", "100000000021"], ["lot", "10000000279"], ["lot", "10000000284"], ["values", "100000000021", "coat"], ["values", "10000000279", "coat"], ["values", "10000000284", "coat"]],
      16: [["lot", "140000000112"], ["lot", "140000000095"], ["gauge"], ["lot", "890000000009"], ["lot", "890000000010"], ["notif", "300000017"]], 17: [["open", "31.08"], ["open", "31.08pm"], ["invoice"], ["figures"], ["scores"], ["notif", "200000058"]], 18: [["lot", "10000000254"], ["notif", "200000053"], ["values", "100000000021", "coat"], ["docs"]]}
def main(a):
    if not a: return print(__doc__)
    c, r = a[0], a[1:]
    if c == "days":
        for x, y in (("01.12.26", "31.12.26"), ("01.06", "30.09")):
            d = D(x)
            while d <= D(y):
                if d.weekday() == 0 or d == D(x):
                    k = d - timedelta(d.weekday()); print(f"week {k.isocalendar()[1]:>2}  " + " ".join(S(k + timedelta(i)) + ("" if work(k + timedelta(i)) else "*") for i in range(5)) + "  " + "; ".join(f"{S(h)} {v}" for h, v in HOL.items() if k <= h <= k + timedelta(4)))
                d += timedelta(1)
        print(f"* = holiday of the sample company (assumed, June to August as in the PP ledger); September 2027 has none\nthe planner is on leave from {S(LEAVE[0])} to {S(LEAVE[1])} and back on Mon 26.07. (PP book chapter 16)")
    elif c == "lots": lots(r)
    elif c == "lot": showlot(LOT[r[0]])
    elif c == "values": values(r[0], r[1] if len(r) > 1 else "")
    elif c == "open": openlist(when(r[0]))
    elif c == "notif":
        if r: notif(r[0])
        else: [print(n["no"], n["typ"], S(D(n["day"])), n["mat"], n["text"], "closed " + n["closed"] if n["closed"] else "open") for n in NOTIF.values()]
    elif c == "stock": stock(r[0])
    elif c == "po": po(); invoice()
    elif c == "invoice": invoice()
    elif c == "deadline": deadline()
    elif c == "mics":
        for k, v in MIC.items(): print(f"{k:9}{v[0]:32}{v[1]:36}" + ("created " + F(D(MADE[k][0])) + ", " + MADE[k][1] if k in MADE else "since 2026"))
    elif c == "orders": orders(when(r[0]) if r else None)
    elif c in ("order", "orders1"): orders(only=r[0]); r[0] == "1000932" and confirm()
    elif c == "confirm": confirm()
    elif c == "cracks": cracks()
    elif c == "plans":
        for g, t, mat, us, since, ch, tx in PLANS: print(f"{t} {g:20}{mat:16}{us}  {since}\n     {tx}\n     " + "; ".join(f"00{i}0 {k} {MIC[k][0]} {MIC[k][1]}" for i, k in enumerate(ch, 1)))
        print("LK-FORCE version 1 until 05.07.: no inspection method, no change documents for results\nLK-FORCE version 2 from 06.07.: inspection method MLK01 (turn the key to 45 degrees, pull at the end of the key bow, read the highest value), change documents during results recording on; order of work on 06.07.: QS31 creates MLK01, QS22 creates version 2 with MLK01 assigned and releases it, QS27 puts version 2 into plan 41, where method, plant and version of MLK01 must be entered again")
    elif c == "codes":
        for t, x in CODES: print(t); [print(f"   catalog {a:20}{b:10}{d}") for a, b, d in x]
        print("usage decisions: " + "; ".join(f"{k} {v[0]}, valuation {v[1]}, score {v[2]}, stock proposal {v[3]}" for k, v in UD.items()))
    elif c == "sampling":
        for x in SPROC: print("  ".join(x))
        print("sampling scheme Z1, acceptance number 0\n  lot size up to      reduced  normal  tightened"); [print(f"  {a:>14,} {b:>12} {n:>7} {t:>10}") for a, b, n, t in SCHEME]
        print("dynamic modification rule Z01, at usage decision, level: inspection lot, criteria material and vendor; any rejected characteristic counts as a rejection whatever the decision code is\n  stage 1 Tightened: 2 accepted -> 2; stage 2 Normal (initial): 3 accepted -> 3, 1 rejected -> 1; stage 3 Reduced: 1 rejected -> 1")
    elif c == "setup": [print(f"{a:22}inspection type {b}  {d}") for a, b, d in SETUP]
    elif c == "info": [print(f"Q-info record {a} vendor {b} plant 1000: {d}") for a, b, d in INFO]; [print(f"QM control key {a}: {b}") for a, b in KEYS]; [print(f"customer control {a} (17.08.2027): {b}") for a, b in CUSTQM]
    elif c == "users": [print(f"{a}  {b}") for a, b in USERS]
    elif c == "dynmod": showdyn(r)
    elif c == "detect": detect()
    elif c == "chart": showchart()
    elif c == "gauge": gauge()
    elif c == "trace": trace()
    elif c == "cert": cert()
    elif c == "day": day(r[0])
    elif c == "scores": showscores()
    elif c == "figures": figures()
    elif c == "steel":
        for d, q, p, g in STEEL6: print(f"{W(D(d))}  {q:>5,} KG  PO {p}  GR {g}  vendor 100001  no certificate recorded")
        print(f"   {len(STEEL6)} receipts, {sum(x[1] for x in STEEL6):,} KG in June\nfrom July on only the purchase orders that matter for the certificate rule stand here; others ordered before 02.07. exist without a number, so show no total stock and no MD04 of steel, only the 500 KG of PO 4500001514 in blocked stock"); [print(f"PO {p[0]} of {p[1]}  vendor {p[2]}  {p[4]:,} KG  received {p[7][0][0]} ({p[7][0][2]})  {p[8]}") for p in PO if p[3] == ST]
        [print(f"certificate {c0} PO {p}: {no}, vendor {v}, goods {g}, paper {x}: {t}") for c0, p, v, no, g, x, t in CERT]
    elif c == "texts":
        for d, w, t, q, h in TEXTS: print(f"{F(D(d))}  {w:32}{q} PC  GEN 30  {t}" + ("" if h else "   (not the turning force)"))
        print(f"   counted by code GEN 30: {len(TEXTS)} entries, {sum(x[3] for x in TEXTS)} PC; read one by one: {sum(x[4] for x in TEXTS)} entries, {sum(x[3] for x in TEXTS if x[4])} PC hard to turn. The assembly line greased and used its locks, so no stock moved; these entries have no document number")
    elif c == "so":
        for n, e, s, sh, mat, q, dl, t in SO: print(f"sales order {n} entered {e} sold-to {s} ship-to {sh} {mat} {q} PC  deliveries " + (", ".join(f"{a} {b} ({d})" for a, b, d in dl) or "-") + f"  {t}")
    elif c == "fgstock":
        print("FG-CABINET-001 in FG01 (assume no other cabinet is there on the morning of 02.08.)\n  Mon 02.08.  +50 into quality inspection (5000006305, lot 40000000011); 7 inspected; decision A the same afternoon: 321 50 (4900001609) -> unrestricted 50, inspection 0\n  Tue 03.08.  +50 straight to unrestricted (5000006310) -> unrestricted 100, nobody inspected the second 50; found in the evening, 344 50 to blocked (4900001613) -> 50 / blocked 50\n  Wed 04.08.  lot 890000000007 by hand, 8 inspected, all good: 343 50 (4900001622) -> unrestricted 100")
        print("  from order 1000935 on: no decision before the last receipt; each morning the cabinets that passed are posted from the lot without a decision (04.08. 50 received, 05.08. 50 posted and 50 received, 06.08. 50 posted and decided)")
    elif c == "chapter":
        for x in CH[int(r[0])]: print(f"\n=== {' '.join(x)}"); main(x)
    elif c == "docs": docs()
    elif c == "check": sys.exit(0 if check() else 1)
    else: print(__doc__)
if __name__ == "__main__": main(sys.argv[1:])
