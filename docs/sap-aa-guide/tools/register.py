#!/usr/bin/env python3
"""register.py [YYYY-MM-DD ...]: the sample asset register of this book, computed month by month (area 01, straight line to zero, whole months).
   Every net book value, monthly depreciation and total in the book comes from here. Without arguments: the key dates used in the chapters."""
import datetime as dt, sys
from fractions import Fraction as F
# asset: (class, text, cost center, [(first month, APC, months)], last month or None)
A = {
 "110001-0": (1100, "Factory building Rayong", 1010, [("2017-01", 36000000, 240)], None),
 "200005-0": (2000, "MIG welding set", 1010, [("2023-01", 600000, 60)], "2027-06"),
 "200006-0": (2000, "Drill press", 1010, [("2023-07", 240000, 60)], "2027-08"),
 "200007-0": (2000, "Hydraulic press 60 T", 1010, [("2025-04", 1500000, 60)], None),
 "200008-0": (2000, "Shearing machine 3 m", 1010, [("2025-01", 1800000, 60)], None),
 "200009-0": (2000, "Press brake 100 T", 1010, [("2024-01", 2400000, 60)], None),
 "200012-0": (2000, "Spot welding machine 35 kVA", 1010, [("2026-12", 1200000, 60)], None),
 "200012-1": (2000, "Robot arm for spot welding", 1010, [("2027-03", 360000, 60)], None),
 "200013-0": (2000, "Air compressor 15 kW", 1010, [("2027-01", 480000, 60)], None),
 "200014-0": (2000, "Electric pallet truck", 1030, [("2027-02", 150000, 60)], None),
 "200020-0": (2000, "Powder coating booth", 1010, [("2027-06", 900000, 60)], None),
 "200021-0": (2000, "Curing oven", 1010, [("2027-06", 600000, 60)], None),
 "310004-0": (3100, "Passenger car", 1040, [("2027-01", 1500000, 60)], None),
 "310005-0": (3100, "Forklift 2.5 T", 1010, [("2025-01", 900000, 60)], None),
 "320011-0": (3200, "Notebook 14 inch (old)", 1040, [("2023-06", 36000, 36)], "2027-08"),
 "320015-0": (3200, "Notebook 14 inch", 1040, [("2026-07", 36000, 36)], None),
 "320017-0": (3200, "UPS 10 kVA", 1040, [("2027-01", 108000, 36)], None),
 "500003-0": (5000, "Office chair (50 PC)", 1040, [("2026-01", 90000, 36)], None),
}
M = lambda s: int(s[:4]) * 12 + int(s[5:7]) - 1
def state(a, m):
    """(APC, accumulated ordinary, accumulated unplanned, depreciation of month m) at the end of month m, events of the chapters included"""
    cls, _, _, parts, last = A[a]; first, apc, n = parts[0]; s = M(first); c = F(apc); acc = un = F(0); dep = F(0)
    if m < s: return F(0), F(0), F(0), F(0)
    end = s + n
    for k in range(s, m + 1):
        if last and k > M(last): return F(0), F(0), F(0), F(0)
        d = F(apc, n) if k < end else F(0)
        if a == "200008-0":                              # chapter 12: post-capitalization 60,000 on 15.02.2027 posts 24,000 of accumulated depreciation for 2025 and 2026 at once
            if k == M("2027-02"): c = F(1860000); acc += 24000
            if k >= M("2027-02") and k < end: d = F(31000) + (1000 if k == M("2027-02") else 0)     # February also catches up January
        if a == "200009-0":                              # chapter 12: impairment 240,000, asset value date 31.12.2027, posted by the run of 12/2027
            if k == M("2027-12"): un += 240000
            if k >= M("2028-01") and k < end: d = F(20000)
        if a == "500003-0" and k > M("2027-11") and k < end: d = F(2250)
        acc += d; dep = d
        if a == "500003-0" and k == M("2027-11"): c -= 9000; acc -= 5750      # chapter 14: 5 of 50 chairs written off on 30.11.2027
        if last and k == M(last): c = acc = un = F(0)                          # retired on the last day of its last month
    return c, acc, un, dep
if __name__ == "__main__":
    f = lambda x: f"{float(x):,.2f}".replace(".00", "")
    for day in sys.argv[1:] or ["2026-12-31", "2027-01-31", "2027-06-30", "2027-11-30", "2027-12-31"]:
        m = M(day); print(f"\n{day}\n{'asset':10} {'text':30} {'APC':>12} {'acc.dep':>12} {'unplanned':>10} {'NBV':>12} {'dep.month':>10} {'dep.year':>10}"); T = [F(0)] * 6
        for a in A:
            c, acc, un, d = state(a, m); y = sum((state(a, k)[3] for k in range(m // 12 * 12, m + 1)), F(0))
            if not (c or y): continue
            v = [c, acc, un, c - acc - un, d, y]; T = [p + q for p, q in zip(T, v)]; print(f"{a:10} {A[a][1]:30} {f(c):>12} {f(acc):>12} {f(un):>10} {f(v[3]):>12} {f(d):>10} {f(y):>10}")
        print(f"{'total':41} {f(T[0]):>12} {f(T[1]):>12} {f(T[2]):>10} {f(T[3]):>12} {f(T[4]):>10} {f(T[5]):>10}")
        by = {}
        for a in A: by[A[a][0]] = [p + q for p, q in zip(by.get(A[a][0], [0, 0, 0, 0]), state(a, m))]
        for c, v in by.items():
            if any(v): print(f"  class {c}: APC {f(v[0])}  acc {f(v[1])}  unplanned {f(v[2])}  NBV {f(v[0]-v[1]-v[2])}  dep.month {f(v[3])}")
    if len(sys.argv) == 1:   # roll-forward of 2027, as the asset history sheet shows it
        s0 = [state(a, M("2026-12")) for a in A]; s1 = [state(a, M("2027-12")) for a in A]; dep = sum(state(a, k)[3] for a in A for k in range(M("2027-01"), M("2027-12") + 1))
        acq = 360000 + 480000 + 150000 + 1500000 + 1500000 + 108000; ret = 600000 + 240000 + 36000 + 9000; retd = 540000 + 200000 + 36000 + 5750
        print("\n2027: APC", f(sum(s[0] for s in s0)), "+ acquisitions", f(acq), "+ post-capitalization 60,000 - retirements", f(ret), "=", f(sum(s[0] for s in s1)))
        print("2027: acc.dep", f(sum(s[1] for s in s0)), "+ depreciation", f(dep), "+ post-capitalization 24,000 - retirements", f(retd), "=", f(sum(s[1] for s in s1)), " unplanned", f(sum(s[2] for s in s1)))
        assert sum(s[0] for s in s0) + acq + 60000 - ret == sum(s[0] for s in s1) and sum(s[1] for s in s0) + dep + 24000 - retd == sum(s[1] for s in s1)
        print("\nrun of each month 2027:", "  ".join(f"{k % 12 + 1:02}: {f(sum(state(a, k)[3] for a in A))}" for k in range(M("2027-01"), M("2027-12") + 1)))
