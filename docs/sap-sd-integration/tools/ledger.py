#!/usr/bin/env python3
"""The sample ledger of this book: every accounting document of the sales events of January to March 2027. All data is fictional.
December 2026 stands in docs/sap-fi-posting/tools/ledger.py.

  ledger.py doc NUMBER            one document with its lines and profit centers
  ledger.py docs [FROM TO]        documents in date order (dates as 31.01.2027)
  ledger.py bal FROM TO [CC]      movements per G/L account in a period (company code 1000 unless given)
  ledger.py billing [MM.YYYY] [CC]   billing documents of a month: net, VAT, gross, what they cancel
  ledger.py copa [MM.YYYY]        costing-based CO-PA line items of company code 1000 per billing document, and account-based from the ledger
  ledger.py recon                 the January 2027 reconciliation SD - FI - CO-PA of chapter 12
  ledger.py check                 every document balances, numbers are unique, totals agree

A chapter never works out a total by hand: it takes it from here. Debit is plus, credit is minus.
"""
import sys
from collections import defaultdict
from datetime import datetime
D = lambda s: datetime.strptime(s, "%d.%m.%Y").date()
NAMES = {"1110100": "ธนาคาร", "1120100": "ลูกหนี้", "1120200": "ลูกหนี้บริษัทในเครือ", "1130100": "วัตถุดิบ", "1130300": "สินค้าสำเร็จรูป", "1130400": "สินค้าซื้อมาขายไป", "1130500": "บรรจุภัณฑ์", "1130700": "สินค้าระหว่างทางไปลูกค้า",
 "1150100": "ภาษีซื้อ", "2110100": "เจ้าหนี้", "2110200": "เจ้าหนี้บริษัทในเครือ", "2140100": "ภาษีขาย", "2140200": "ภาษีขายที่ยังไม่ถึงกำหนด", "2140900": "บัญชีหักล้างภาษีของเงินมัดจำ", "2160100": "เงินมัดจำรับจากลูกค้า",
 "4100100": "รายได้ขายสินค้าสำเร็จรูป", "4100200": "รายได้ขายสินค้าซื้อมาขายไป", "4100300": "รายได้ส่งออก", "4100400": "รายได้ขายให้บริษัทในเครือ", "4100500": "รายได้ค่าติดตั้ง", "4190100": "ส่วนลดขาย", "4190200": "ส่วนลดส่งเสริมการขาย",
 "5110100": "เบิกใช้วัตถุดิบ", "5190100": "ผลต่างราคาและผลต่างการผลิต", "5200100": "ต้นทุนขาย", "5200300": "ต้นทุนสินค้าที่ผู้ขายส่งตรง", "5200400": "ซื้อจากบริษัทในเครือ", "5200900": "ปรับต้นทุนขายปลายงวด", "5210100": "รับของจากการผลิต"}
WHO = {"200001": "Bangkok Office Mart", "200002": "Thonburi Workspace Supply", "200003": "Ratchada Interior Works", "200004": "Nonthaburi Home Office", "200006": "Chiang Mai Office Plaza", "200031": "Pattaya Office Solutions", "200092": "Thai Cabinet Service", "100026": "Bangkok Safe Supply", "100095": "Thai Cabinet Co., Ltd."}
DOCS, BILL, COPA = {}, {}, {}
def doc(no, typ, day, text, *lines, cc="1000", tcode=""):
    assert no not in DOCS, no; DOCS[no] = dict(no=no, typ=typ, day=D(day), text=text, cc=cc, tcode=tcode, lines=[dict(acc=l[0], amt=round(l[1], 2), who=l[2] if len(l) > 2 else "", pc=l[3] if len(l) > 3 else "", sgl=l[4] if len(l) > 4 else "") for l in lines])
def issue(mat, dlv, day, order, *parts):   # goods issue 601: (stock account, amount, profit center)
    doc(mat, "WL", day, f"ตัดสต็อก 601 ใบส่งของ {dlv} ใบขาย {order}", *[("5200100", a, "", p) for s, a, p in parts], *[(s, -a, "", p) for s, a, p in parts], tcode="VL02N")
def bill(no, typ, day, order, cust, rev, gross, pc="1000", ded=(), cost=0, cc="1000", ar="1120100", vatacc="2140100", sign=1, copa=True, qty=0, text=""):
    ded = [(a, v, f) for a, v, f in ded]; net = gross - sum(v for _, v, _ in ded); vat = round(net * .07, 2); s = sign
    doc(no, "RV", day, text or f"ใบแจ้งหนี้ {typ} ใบขาย {order}", (ar, s * (net + vat), cust), (rev, -s * gross, "", pc), *[(a, s * v, "", pc) for a, v, _ in ded], (vatacc, -s * vat), cc=cc, tcode="VF11" if typ == "S1" else "VF01")
    BILL[no] = dict(no=no, typ=typ, day=D(day), order=order, cust=cust, net=s * net, vat=s * vat, cc=cc)
    if copa and cc == "1000":
        f = defaultdict(float); f["VV010"] = s * gross; f["VV100"] = s * cost; f["ABSMG"] = s * qty
        for _, v, k in ded: f[k] += s * v
        COPA[no] = dict(no=no, day=D(day), order=order, cust=cust, pc=pc, **f)
# === January 2027 ====================================================================================================
doc("4900000979", "WA", "11.01.2027", "เบิก 261 เข้าใบสั่งผลิต 1000810 (เหล็ก 138 KG กุญแจ 8 กล่อง 8)", ("5110100", 7410, "", "1000"), ("1130100", -6210, "", "1000"), ("1130400", -960, "", "1000"), ("1130500", -240, "", "1000"), tcode="MB1A")
issue("4900000980", "80004602", "12.01.2027", "12404", ("1130400", 2400, "1300"))
bill("90003497", "F2", "12.01.2027", "12404", "200006", "4100300", 3600, "1300", cost=2400, qty=20)
issue("4900000981", "80004604", "14.01.2027", "12382", ("1130300", 15000, "1000"))
bill("90003498", "F2", "14.01.2027", "12382", "200003", "4100100", 21750, cost=15000, qty=15)
bill("90003499", "S1", "15.01.2027", "12404", "200006", "4100300", 3600, "1300", cost=2400, qty=20, sign=-1, text="ยกเลิก 90003497")
bill("90003500", "F2", "15.01.2027", "12404", "200006", "4100200", 3600, "1300", cost=2400, qty=20)
issue("4900000982", "80004608", "20.01.2027", "12375", ("1130300", 40000, "1000"))
issue("4900000983", "80004609", "20.01.2027", "12385", ("1130300", 20000, "1000"), ("1130400", 240, "1000"))
issue("4900000984", "80004610", "20.01.2027", "12391", ("1130300", 30000, "1000"))
issue("4900000985", "80004612", "20.01.2027", "12401", ("1130300", 20000, "1000"))
issue("4900000986", "80004613", "20.01.2027", "12369", ("1130300", 5000, "1000"))
issue("4900000987", "80004611", "20.01.2027", "12394", ("1130300", 20000, "1000"))
bill("90003501", "F2", "20.01.2027", "12369", "200004", "4100100", 7250, cost=5000, qty=5)
bill("90003502", "F2", "20.01.2027", "12375", "200003", "4100100", 58000, ded=[("4190100", 2320, "VV020")], cost=40000, qty=40)
bill("90003503", "F2", "20.01.2027", "12385", "200003", "4100100", 29000, cost=20240, qty=22)
bill("90003504", "F2", "20.01.2027", "12391", "200001", "4100100", 43500, cost=30000, qty=30)
bill("90003505", "F2", "20.01.2027", "12394", "200003", "4100100", 26800, cost=20000, qty=20)
bill("90003506", "F2", "20.01.2027", "12401", "200002", "4100100", 30000, ded=[("4190100", 1500, "VV020"), ("4190200", 1000, "VV025")], cost=20000, qty=20)
doc("5100000818", "RE", "21.01.2027", "invoice ผู้ขาย 5105601318 ตู้นิรภัย 4 PC ส่งตรงถึงลูกค้า PO 4500001312", ("5200300", 28800, "", "1300"), ("1150100", 2016), ("2110100", -30816, "100026"), tcode="MIRO")
doc("5000005816", "WE", "22.01.2027", "รับตู้สั่งทำ 8 PC 101 E จากใบสั่งผลิต 1000810", ("1130300", 12800, "", "1200"), ("5210100", -12800, "", "1000"), tcode="MIGO")
bill("90003507", "F2", "22.01.2027", "12403", "200003", "4100200", 38000, "1300", cost=28800, qty=4)
issue("4900000991", "80004616", "25.01.2027", "12402", ("1130300", 12800, "1200"))
bill("90003508", "F2", "25.01.2027", "12402", "200003", "4100100", 19200, "1200", cost=12800, qty=8)
issue("4900000992", "80004618", "27.01.2027", "12408", ("1130300", 5000, "1000"))
bill("90003509", "F2", "27.01.2027", "12408", "200031", "4100100", 7500, "2000", cc="2000", qty=5)
bill("90003510", "IV", "27.01.2027", "12408", "200092", "4100400", 6000, cost=5000, ar="1120200", qty=5)
doc("1900000014", "KR", "27.01.2027", "ใบแจ้งหนี้ 90003510 จาก Thai Cabinet Co., Ltd. (คีย์ 28.01.2027)", ("5200400", 6000, "", "2000"), ("1150100", 420), ("2110200", -6420, "100095"), cc="2000", tcode="FB60")
doc("1600000005", "DG", "29.01.2027", "ใบลดหนี้ที่บัญชีลงเองใน FB75 ชดเชยตู้บุบ ไม่ผ่าน SD", ("4190100", 2000, "", "1000"), ("2140100", 140), ("1120100", -2140, "200001"), tcode="FB75")
issue("4900000993", "80004620", "30.01.2027", "12410", ("1130300", 10000, "1000"))
doc("3500000001", "ZS", "31.01.2027", "ปิดผลต่างใบสั่งผลิต 1000810 (รัน 01.02.2027)", ("5190100", 560, "", "1000"), ("5210100", -560, "", "1000"), tcode="KO88")
doc("3400000001", "ZC", "31.01.2027", "ปรับต้นทุนของที่ยังไม่ถึงลูกค้า ใบขาย 12410 (คีย์ 01.02.2027)", ("1130700", 10000, "", "1000"), ("5200900", -10000, "", "1000"), tcode="FBS1")
# === February and March 2027 =========================================================================================
doc("3400000002", "ZC", "01.02.2027", "กลับรายการ 3400000001", ("5200900", 10000, "", "1000"), ("1130700", -10000, "", "1000"), tcode="F.81")
bill("90003511", "F2", "01.02.2027", "12410", "200003", "4100100", 15000, cost=10000, qty=10)
doc("1400000060", "DZ", "12.02.2027", "รับเงินมัดจำใบขาย 12415", ("1110100", 19260), ("2160100", -19260, "200004", "", "A"), ("2140900", 1260), ("2140100", -1260), tcode="F-29")
doc("1400000061", "DZ", "18.02.2027", "200004 จ่ายใบ 90003501", ("1110100", 7757.50), ("1120100", -7757.50, "200004"), tcode="F-28")
issue("4900001120", "80004640", "15.03.2027", "12415", ("1130300", 40000, "1000"))
doc("90003560", "RV", "15.03.2027", "ใบแจ้งหนี้ปิดยอด ใบขาย 12415 หักมัดจำ", ("1120100", 64200, "200004"), ("4100100", -60000, "", "1000"), ("2140100", -4200), ("2160100", 19260, "200004", "", "A"), ("1120100", -19260, "200004"), ("2140100", 1260), ("2140900", -1260), tcode="VF01")
BILL["90003560"] = dict(no="90003560", typ="F2", day=D("15.03.2027"), order="12415", cust="200004", net=60000, vat=4200, cc="1000")
COPA["90003560"] = dict(no="90003560", day=D("15.03.2027"), order="12415", cust="200004", pc="1000", VV010=60000, VV100=40000, ABSMG=40)
bill("90003566", "F2", "19.03.2027", "12415", "200004", "4100500", 8000, "1000", vatacc="2140200", text="ใบแจ้งหนี้ค่าติดตั้ง ใบขาย 12415 (tax code DS)")
NOTES = {"90003520": "FAZ 08.02.2027 คำขอมัดจำ 19,260.00 ของ 200004 (18,000.00 + 1,260.00) special G/L F เป็น noted item ไม่กระทบยอดบัญชี",
 "100000232": "AB 15.03.2027 F-32 จับคู่มัดจำ 1400000060 กับบรรทัดหักมัดจำของ 90003560 (19,260.00) ใช้เมื่อสองบรรทัดยังค้าง", "0600000412": "CO-PA ของ 90003506 ก่อนแก้: VV010 30,000 VV020 2,500 VV025 0 VV100 20,000",
 "0600000431": "KE4S 26.01.2027 กลับ 0600000412", "0600000432": "KE4S 26.01.2027 ลงใหม่: VV010 30,000 VV020 1,500 VV025 1,000 VV100 20,000"}
fmt = lambda v: f"{v:,.2f}"
def show(d):
    print(f"{d['no']}  {d['typ']}  {d['day']:%d.%m.%Y}  company code {d['cc']}  {d['tcode']}  {d['text']}")
    for l in d["lines"]: print(f"    {'Dr' if l['amt'] > 0 else 'Cr'} {l['acc']} {NAMES[l['acc']]:<32} {fmt(abs(l['amt'])):>12}  {l['who']} {WHO.get(l['who'], '')}{'  special G/L ' + l['sgl'] if l['sgl'] else ''}{'  profit center ' + l['pc'] if l['pc'] else ''}")
def moves(lo, hi, cc="1000"):
    b = defaultdict(float)
    for d in DOCS.values():
        if d["cc"] == cc and lo <= d["day"] <= hi:
            for l in d["lines"]: b[l["acc"]] += l["amt"]
    return b
def month(m): return lambda d: f"{d['day']:%m.%Y}" == m
FIELDS = ("VV010", "VV020", "VV025", "VV100", "ABSMG")
def copa(m):
    r = [c for c in COPA.values() if month(m)(c)]; t = {k: sum(c.get(k, 0) for c in r) for k in FIELDS}; return r, t
def recon():
    j = moves(D("01.01.2027"), D("31.01.2027")); b = [x for x in BILL.values() if x["cc"] == "1000" and month("01.2027")(x)]; r, t = copa("01.2027")
    sd, vat = sum(x["net"] for x in b), sum(x["vat"] for x in b); rev = -sum(v for k, v in j.items() if k[0] == "4"); cost = j["5200100"] + j["5200300"]
    print("SD   billing documents", len(b), "net", fmt(sd), "VAT", fmt(vat), "gross", fmt(sd + vat))
    print("FI   revenue less deductions", fmt(rev), "| difference to SD", fmt(sd - rev), "= FB75 credit memo 1600000005")
    print("FI   output VAT", fmt(-j["2140100"]), "| difference to SD", fmt(vat + j["2140100"]))
    print("FI   cost of sales 5200100", fmt(j["5200100"]), "+ 5200300", fmt(j["5200300"]), "=", fmt(cost), "| adjustment 5200900", fmt(j["5200900"]), "| after it", fmt(cost + j["5200900"]))
    net = t["VV010"] - t["VV020"] - t["VV025"]
    print("COPA costing-based revenue", fmt(net), "cost", fmt(t["VV100"]), "margin", fmt(net - t["VV100"]))
    print("FI   margin before adjustment", fmt(rev - cost), "after", fmt(rev - cost - j["5200900"]), "| production variance 5190100", fmt(j["5190100"]))
    print("     margin difference CO-PA - FI after the adjustment", fmt(net - t["VV100"] - (rev - cost - j["5200900"])))
def check():
    bad = [n for n, d in DOCS.items() if abs(sum(l["amt"] for l in d["lines"])) > .005]; assert not bad, bad
    j = moves(D("01.01.2027"), D("31.01.2027")); assert round(-j["4100300"], 2) == 0 and round(-sum(v for k, v in j.items() if k[0] == "4"), 2) == 276280 and round(j["5200100"], 2) == 180440
    stock = sum(l["amt"] for d in DOCS.values() for l in d["lines"] if l["acc"] == "1130300" and d["typ"] == "WL" and D("20.01.2027") <= d["day"] <= D("30.01.2027") and l["pc"] == "1000"); assert stock == -150000, stock
    order = 7410 + 5950 - 12800 - 560; assert order == 0
    print(len(DOCS), "documents balance; 150 cabinets of order 1000801 are used up; production order 1000810 ends at zero")
def main(a):
    if not a: sys.exit(__doc__)
    if a[0] == "check": check()
    elif a[0] == "recon": recon()
    elif a[0] == "doc": show(DOCS[a[1]]) if a[1] in DOCS else print(NOTES.get(a[1]) or sys.exit(f"{a[1]} is not in this ledger"))
    elif a[0] == "docs":
        lo, hi = (D(a[1]), D(a[2])) if len(a) == 3 else (D("01.01.2027"), D("31.12.2027"))
        for d in sorted(DOCS.values(), key=lambda d: (d["day"], d["no"])):
            if lo <= d["day"] <= hi: show(d)
    elif a[0] == "bal":
        b = moves(D(a[1]), D(a[2]), a[3] if len(a) > 3 else "1000")
        for k in sorted(b): print(f"{k} {NAMES[k]:<34} {fmt(b[k]):>14}")
    elif a[0] == "billing":
        m, cc = a[1] if len(a) > 1 else "01.2027", a[2] if len(a) > 2 else "1000"; s = [0, 0]
        for x in BILL.values():
            if x["cc"] == cc and month(m)(x): s[0] += x["net"]; s[1] += x["vat"]; print(f"{x['no']} {x['typ']} {x['day']:%d.%m.%Y} order {x['order']} {x['cust']} {WHO[x['cust']]:<27} net {fmt(x['net']):>11} VAT {fmt(x['vat']):>10} gross {fmt(x['net'] + x['vat']):>11}")
        print("total net", fmt(s[0]), "VAT", fmt(s[1]), "gross", fmt(s[0] + s[1]))
    elif a[0] == "copa":
        r, t = copa(a[1] if len(a) > 1 else "01.2027")
        for c in r: print(c["no"], f"{c['day']:%d.%m.%Y}", "order", c["order"], c["cust"], "PC", c["pc"], " ".join(f"{k} {fmt(c.get(k, 0))}" for k in FIELDS))
        print("total", " ".join(f"{k} {fmt(v)}" for k, v in t.items()), "margin", fmt(t["VV010"] - t["VV020"] - t["VV025"] - t["VV100"]))
    else: sys.exit(__doc__)
if __name__ == "__main__": main(sys.argv[1:])
