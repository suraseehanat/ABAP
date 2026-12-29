# โครงสร้างของ CO: controlling area, cost element ที่เป็นบัญชี G/L, cost center, profit center

อังคารที่ 22.12.2026 ผู้จัดการฝ่ายผลิตเดินมาถามบัญชีต้นทุนว่า ทำไมค่าไฟของสำนักงานถึงมาอยู่ที่ฝ่ายผลิต คำตอบคือไซต์ระยองมีมิเตอร์ไฟตัวเดียว ค่าไฟทั้งก้อนจึงลงที่ cost center 1010 ฝ่ายผลิต ส่วนค่าทำความสะอาดกลับด้านกัน เดือนนี้ลงที่ 1040 สำนักงานทั้ง 20,000.00 บาท แล้วเมื่อวานบัญชีต้องลงเอกสารอีกใบเพื่อย้ายส่วนของโรงอาหาร 5,000.00 บาทไปให้ 1010 (คู่มือ SAP FI บทที่ 3) ถ้าไม่เปลี่ยนวิธี เดือนหน้าก็ต้องย้ายด้วยมืออีก และค่าไฟก็ยังอยู่ผิดที่ทั้งก้อน

ทางแก้คือเปิดที่พักต้นทุนกลางหนึ่งตัว คือ cost center 1090 อาคารและสาธารณูปโภค ค่าไฟกับค่าทำความสะอาดของไซต์ระยองลงที่นี่ก้อนเดียว แล้วสิ้นเดือนให้ระบบแบ่งตามพื้นที่ที่แต่ละหน่วยงานใช้ บทนี้สร้าง 1090 พร้อมทุกอย่างที่การแบ่งต้องใช้ และเล่าไปด้วยว่าโครงสร้างของ CO แต่ละชิ้นผูกกันอย่างไร บทนี้ใช้ SAP S/4HANA Finance 1605 เรียกสั้นว่า 1605 รหัส ชื่อ และยอดเงินของบริษัท ไทยแคบิเนต จำกัด เป็นค่าสมมติทั้งหมด

```flow
id: ch02-map
caption: 1090 ผูกกับอะไรบ้าง ลูกศรที่ออกจาก 1090 คือช่องที่ต้องกรอกใน KS01
colW: 160
gapX: 74
nodes:
  - {id: bk, at: [1, 0], t: "Company code", s: "1000 อยู่ในงบบริษัทไหน", k: fi}
  - {id: ca, at: [3, 0], t: "Controlling area", s: "1000 ดูใน OKKP", k: dec}
  - {id: ac, at: [0, 1], t: "Cost element", s: "5450100 ดูใน FS00", k: fi}
  - {id: cc, at: [1, 1], t: "Cost center", s: "1090 สร้างใน KS01", k: start}
  - {id: gr, at: [2, 1], t: "กลุ่ม TCAB-ADM", s: "ดูใน KSH3", k: sap}
  - {id: top, at: [3, 1], t: "TCAB", s: "กลุ่มบนสุดของผัง", k: sap}
  - {id: pc, at: [1, 2], t: "Profit center", s: "1000 นับเป็นสายไหน", k: proc}
edges:
  - [ac, cc, "ลงบัญชี"]
  - [cc, bk, "", {o: t, i: b}]
  - [cc, gr, "อยู่ในกลุ่ม"]
  - [cc, pc, "", {o: b, i: t}]
  - [gr, top]
  - [bk, ca, "ผูกไว้กับ", {o: r, i: l}]
  - [top, ca, "", {o: t, i: b}]
```

| คำ | คืออะไร | ในตัวอย่าง |
|---|---|---|
| **Controlling area** | ขอบเขตที่ทำบัญชีต้นทุนร่วมกัน การปันส่วนทำได้เฉพาะภายในขอบเขตเดียวกัน [@help-dd3dd253] | 1000 รวม company code 1000 กับ 2000 |
| **Cost center** | หน่วยงานหรือที่ที่ต้นทุนเกิด แบ่งให้ชัดว่าใครรับผิดชอบ [@help-a30ad553] | 1090 |
| **Cost element** | บัญชี G/L ที่ CO รับรู้เป็นต้นทุน บอกว่าเป็นค่าอะไร [@help-f9acc253] | 5450100 ค่าไฟ |
| **ลำดับชั้นมาตรฐาน** (standard hierarchy) | ผังกลุ่มที่ cost center ทุกตัวต้องอยู่ ตัวละหนึ่งที่ [@help-512ec653] | TCAB |
| **Profit center** | สายธุรกิจที่ดูกำไรแยก ระบบหาให้จากผู้รับต้นทุนตัวจริง [@help-450aec51] | 1000 Standard cabinets |

## ก่อนสร้างต้องมีอะไรพร้อม

| ต้องมี | ใครเตรียม | ถ้าขาด |
|---|---|---|
| Controlling area ที่ตั้งกลุ่มบนสุดของลำดับชั้นมาตรฐานแล้ว [@help-b90ad553] | ทีม SAP ใน `OKKP` | ไม่มีที่ให้ 1090 สังกัด |
| กลุ่ม TCAB-ADM ใต้ TCAB | บัญชีต้นทุน | ช่อง Hierarchy Area ไม่มีค่าให้เลือก |
| Cost center category ที่ตรงกับงาน | ทีม SAP ใน `OKA2` | ค่าตั้งต้นของช่องล็อกผิด |
| Profit center 1000 ที่ใช้ได้ครบช่วงของ 1090 | บัญชีต้นทุน (บทที่ 15) | บันทึกแล้วติด `KS 150` |
| ข้อตกลงว่าใครดูแลยอดและใช้อะไรแบ่ง | ผู้จัดการแต่ละฝ่าย | ไม่มีใครตอบเรื่องยอดของ 1090 |

## ขั้นที่ 1 ดูค่าหลักของ controlling area

เปิดจอของ CO ครั้งแรก ระบบถามว่าใช้ controlling area ไหน แล้วจำไว้เป็น user parameter ชื่อ CAC ถ้าเปลี่ยนที่ Extras > Set CO Area จะเปลี่ยนทุกหน้าต่างที่คุณเปิดอยู่ [@help-9d01d653]

ค่าของ controlling area ตั้งใน `OKKP` จอนี้เป็นของทีม SAP คนใช้งานขอภาพมาดูก็พอ นอกจากค่าหลักในรูป ที่นี่ยังเปิดแต่ละส่วนของ CO ให้ทำงาน เช่น cost center ใบสั่งงาน และ CO-PA [@help-04bad653] และผูก company code เข้ามา จะให้หนึ่งบริษัทมี controlling area ของตัวเองหรือหลายบริษัทใช้ร่วมกันก็ได้ แต่เลือกแล้วเปลี่ยนยาก [@help-7ae7ed51]

```sapgui
id: ch02-okkp
caption: OKKP ค่าหลักของ controlling area 1000 ห้าค่าที่บังคับสิ่งที่คุณกรอกได้ในขั้นต่อไป
tcode: OKKP
title: "Maintain Controlling Area: Basic data"
body:
  - rows:
      - [{l: Controlling Area, v: "1000", w: 5, ro: true}, {l: Name, v: Thai Cabinet, w: 22}]
  - group: Basic data
    rows:
      - [{l: "CoCd -> CO Area", v: "2", w: 3, f4: true, d: Cross-company-code cost accounting, n: 1}]
      - [{l: Currency Type, v: "10", w: 3, f4: true, d: Company code currency}, {l: Currency, v: THB, w: 5, n: 2}]
      - [{l: Chart of Accounts, v: "1000", w: 5, f4: true, d: Thai Cabinet CoA, n: 3}]
      - [{l: Fiscal Year Variant, v: K4, w: 3, f4: true, d: "Calendar year, 4 special periods", n: 4}]
      - [{l: CCtr Std. Hierarchy, v: TCAB, w: 13, f4: true, n: 5}]
notes:
  - "หลายบริษัทใช้ร่วมกัน จึงต้องกรอก Company Code ใน `KS01` เอง ถ้าเป็นหนึ่งต่อหนึ่ง ระบบใส่ให้ [@help-7e9c0152] เก็บที่ `TKA01-KOKFI`"
  - "สกุลเงินที่ CO ใช้คิดต้นทุน ค่า 10 คือเอาตาม company code [@help-f641de53] เก็บที่ `TKA01-WAERS`"
  - "ผังบัญชีเดียวกันทุก company code ในขอบเขตนี้ [@help-dd3dd253] เก็บที่ `TKA01-KTOPL`"
  - "ปีบัญชีและงวด ใน 1605 ต้องเหมือน FI ทุกอย่างรวมทั้งงวดพิเศษ [@help-276e8854] เก็บที่ `TKA01-LMONA`"
  - "กลุ่มบนสุดของลำดับชั้นมาตรฐาน กลุ่มที่ใส่ใน `KS01` ต้องอยู่ใต้ตัวนี้ เก็บที่ `TKA01-KHINR`"
```

## ขั้นที่ 2 เลือกกลุ่มในลำดับชั้นมาตรฐาน

พิมพ์ `KSH3` ใส่กลุ่ม TCAB แล้วเปิดดูโครงสร้าง จอ `OKENN` แสดงผังเดียวกันพร้อมทะเบียนของตัวที่เลือก ส่วน `OKEON` ใช้แก้ [@help-9979fa51]

```sapgui
id: ch02-hier
caption: KSH3 ลำดับชั้นมาตรฐานก่อนสร้าง 1090 กลุ่ม TCAB-ADM มี 1040 อยู่ตัวเดียว
tcode: KSH3
title: "Display Cost Center Group: Structure"
menu: [Group, Edit, Goto, Extras, Environment, System, Help]
body:
  - rows:
      - [{l: Controlling Area, v: "1000", w: 5, ro: true, d: Thai Cabinet}]
  - tree:
      - {t: "TCAB  Thai Cabinet", n: 1}
      - {t: "TCAB-PROD  Production and maintenance", i: 1}
      - {t: "1010  Production", i: 2, leaf: true}
      - {t: "1020  Maintenance", i: 2, leaf: true}
      - {t: "TCAB-LOG  Logistics", i: 1}
      - {t: "1030  Bangna warehouse", i: 2, leaf: true}
      - {t: "TCAB-ADM  Administration and site", i: 1, n: 2}
      - {t: "1040  Office", i: 2, leaf: true}
      - {t: "TCAB-SAL  Sales", i: 1}
      - {t: "1050  Sales and marketing", i: 2, leaf: true}
notes:
  - "กลุ่มบนสุดของผัง ใส่ cost center ไว้ตรงนี้ไม่ได้ ต้องอยู่ในกลุ่มข้างล่าง [@help-a60ad553]"
  - "กลุ่มที่ 1090 จะเข้าไปอยู่ เพราะค่าไฟและค่าทำความสะอาดเป็นเรื่องของทั้งไซต์ ไม่ใช่ของฝ่ายผลิต"
```

ก่อนปันส่วน ยอดของ 1090 จะรวมอยู่ในกลุ่มที่เลือก ถ้าใส่ไว้ใต้ TCAB-PROD ผู้จัดการฝ่ายผลิตที่เปิดรายงานกลางเดือนจะเห็นค่าไฟทั้งไซต์อยู่ในยอดของเขาเหมือนเดิม จึงเลือก TCAB-ADM

กลุ่มไม่มีช่วงวันที่ [@help-7d0ad553] วันนี้สร้าง 1090 เสร็จ ชื่อจะขึ้นในผังทันที ถึงจะยังลงบัญชีไม่ได้จนถึง 01.01.2027 ถ้าจะจัดผังใหม่ทั้งชุดตอนขึ้นปี ให้ทำสำเนาผังเดิมไว้ก่อน เพราะรายงานใช้ผังปัจจุบันกับทุกงวดรวมถึงงวดเก่า [@help-5a2ec653]

::: warn สร้างหรือแก้จาก OKEON ต้องกด Activate
`OKEON` สร้าง cost center ได้ด้วย แต่ระบบเก็บเป็นฉบับ inactive ก่อน ซึ่งใช้ลงบัญชีไม่ได้ [@help-8e1bd553] ต้องเลือกตัวนั้นแล้วกด Activate ให้สถานะเปลี่ยนจากแดงเป็นเขียว [@help-7a6cd753] ฉบับ inactive แก้ใน `KS02` ก็ไม่ได้ [@help-8e1bd553] บทนี้จึงสร้างจาก `KS01`
:::

## ขั้นที่ 3 สร้าง cost center 1090

พิมพ์ `KS01` หรือในเมนู Cost Center Accounting เลือก Master Data > Cost Centers > Individual Processing > Create [@help-866bd053] จอแรกใส่ Cost Center 1090 กับ Valid From 01.01.2027 ถึง 31.12.9999 จะใส่ตัวอื่นเป็นต้นแบบก็ได้ [@help-3df20852] แต่ค่าทุกช่องจะตามมาด้วย ครั้งนี้จึงเว้นว่าง แล้วกด Master Data

ทำไมต้องเป็นช่วงวันที่นี้

- **เริ่ม 01.01.2027** ต้นทุนของปี 2026 จะได้อยู่ที่เดิมทั้งปี เทียบกันได้ และแผนปี 2027 ที่เริ่มทำพรุ่งนี้ (บทที่ 5) จะวางที่ 1090 ได้ครบสิบสองงวด
- **ถึง 31.12.9999** ถ้าใส่แค่สิ้นปี ปีหน้าต้องสร้างใหม่ [@help-790ad553]

```sapgui
id: ch02-ks01
caption: KS01 แท็บ Basic data ของ 1090 ช่องในแท็บนี้ตัดสินว่าต้นทุนไปขึ้นในรายงานของใคร
tcode: KS01
title: "Create Cost Center: Basic Screen"
menu: [Cost Center, Edit, Goto, Extras, Environment, System, Help]
head:
  - rows:
      - [{l: Cost Center, v: "1090", w: 11, ro: true}, {l: Controlling Area, v: "1000", w: 5, ro: true}]
      - [{l: Valid From, v: 01.01.2027, w: 11, ro: true}, {l: to, v: 31.12.9999, w: 11, ro: true, n: 1}]
tabs: [Basic data, Control, Templates, Address, Communication, History]
active: 0
body:
  - group: Names
    rows:
      - [{l: Name, v: Building utilities, w: 21, n: 2}]
      - [{l: Description, v: Building and utilities, w: 41}]
  - group: Basic data
    rows:
      - [{l: Person Responsible, v: Maintenance manager, w: 21, n: 3}]
      - [{l: Cost Center Category, v: H, w: 2, f4: true, d: Service cost center, n: 4}]
      - [{l: Hierarchy Area, v: TCAB-ADM, w: 13, f4: true, d: Administration and site, n: 5}]
      - [{l: Company Code, v: "1000", w: 5, f4: true, d: "Thai Cabinet Co., Ltd.", n: 6}]
      - [{l: Business Area, v: "", w: 5, f4: true}]
      - [{l: Currency, v: THB, w: 6, f4: true, d: Thai Baht}]
      - [{l: Profit Center, v: "1000", w: 11, f4: true, d: Standard cabinets, n: 7}]
status: {k: S, t: "Cost center has been created"}
notes:
  - "ช่วงวันที่ใช้งาน เก็บที่ `CSKS-DATAB` กับ `CSKS-DATBI`"
  - "ชื่อสั้น 20 ตัวอักษร ใช้ในรายงานที่คอลัมน์แคบ ชื่อเต็มใส่ที่ Description ได้ 40 ตัว เก็บที่ `CSKT-KTEXT` กับ `CSKT-LTEXT`"
  - "คนที่ต้องตอบเรื่องยอด ใส่ชื่อตำแหน่งแทนชื่อคน จะได้ไม่ต้องแก้ทุกครั้งที่มีคนย้าย ช่องนี้พิมพ์อะไรก็ได้ ระบบไม่ตรวจกับทะเบียนผู้ใช้ [@ds-verak_user] เก็บที่ `CSKS-VERAK`"
  - "ประเภทของหน่วยงาน กำหนดค่าตั้งต้นของช่องล็อก และ activity type ที่ใช้ได้ [@ds-kosar] เก็บที่ `CSKS-KOSAR`"
  - "กลุ่มในลำดับชั้นมาตรฐานจากขั้นที่ 2 เก็บที่ `CSKS-KHINR`"
  - "ใบแจ้งหนี้ของ company code 2000 จะลงที่ 1090 ไม่ได้ เก็บที่ `CSKS-BUKRS`"
  - "ต้นทุนทุกบาทที่ลง 1090 ได้ profit center นี้ตามไปเอง เก็บที่ `CSKS-PRCTR`"
```

Category H ในตัวอย่างของ SAP คือหน่วยงานบริการ [@help-5d2ec653] แต่ตัวอักษรและความหมายเป็นค่าที่แต่ละบริษัทตั้งเอง [@ds-kosar] ถามทีม SAP ก่อนเลือก

ช่อง Business Area ปล่อยว่างได้ ยกเว้น company code ที่ทำงบแยกตาม business area [@help-7e9c0152] ถ้าบริษัททำงบกำไรขาดทุนแบบแยกตามหน้าที่งาน (cost of sales accounting) จะมีช่อง Functional Area เพิ่มมา ให้ใส่ตั้งแต่วันสร้าง เพราะแก้หลังมีรายการแล้วจะติด `FH 600` "Transaction data already exists. See long text" [@help-4350d753; @ds-fh]

ช่อง Profit Center เว้นไว้ก็บันทึกได้ ระบบแค่เตือน [@help-7e9c0152] แต่ต้นทุนที่ลงมาจะไม่มี profit center หรือไปอยู่ที่ profit center กลางที่ชื่อ dummy ถ้าบริษัทยังใช้ระบบ profit center แบบเก่า SAP จึงแนะนำให้ผูกทุกตัว [@help-926cd753] เรื่องนี้อยู่ในบทที่ 15

ก่อนบันทึก เปิดแท็บ Control ดูช่องล็อก ค่าที่เห็นเป็นค่าตั้งต้นจาก category แก้ได้ที่แท็บนี้ [@ds-bkzkp]

```sapgui
id: ch02-ks01-control
caption: KS01 แท็บ Control ติ๊กแปลว่าล็อก 1090 รับและส่งต้นทุนได้ แต่ไม่รับรายได้
tcode: KS01
title: "Create Cost Center: Basic Screen"
menu: [Cost Center, Edit, Goto, Extras, Environment, System, Help]
head:
  - rows:
      - [{l: Cost Center, v: "1090", w: 11, ro: true, d: Building utilities}]
      - [{l: Valid From, v: 01.01.2027, w: 11, ro: true}, {l: to, v: 31.12.9999, w: 11, ro: true}]
tabs: [Basic data, Control, Templates, Address, Communication, History]
active: 1
body:
  - rows:
      - [{cb: false, l: Record Quantity, n: 1}]
  - cols2:
      - - group: "Lock indicator: Actual"
          rows:
            - [{cb: false, l: Actual primary costs, n: 2}]
            - [{cb: false, l: Actual secondary costs, n: 3}]
            - [{cb: true, l: Actual revenues, n: 4}]
            - [{cb: false, l: Commitment update, n: 5}]
      - - group: "Lock indicator: Plan"
          rows:
            - [{cb: false, l: Plan primary costs}]
            - [{cb: false, l: Plan secondary costs}]
            - [{cb: true, l: Plan revenues}]
notes:
  - "ติ๊กแล้วระบบเตือนเมื่อลงค่าใช้จ่ายโดยไม่ใส่ปริมาณ [@help-ab0ad553] เก็บที่ `CSKS-MGEFL`"
  - "ค่าใช้จ่ายจาก FI และ MM ล็อกเมื่อเลิกใช้ เก็บที่ `CSKS-BKZKP`"
  - "ต้นทุนที่โอนกันใน CO โดยปกติกันแค่ขารับ ขาส่งยังออกได้ [@ds-bkzks] เก็บที่ `CSKS-BKZKS`"
  - "1090 ไม่มีรายได้ของตัวเอง จึงล็อกไว้กันคีย์ผิด เก็บที่ `CSKS-BKZER`"
  - "ถ้าติ๊ก ใบสั่งซื้อที่ชี้มาที่นี่จะไม่ขึ้นเป็น commitment คือเงินที่ผูกพันไว้แล้ว (บทที่ 7) เก็บที่ `CSKS-BKZOB`"
```

กด Save ได้ `KS 005` "Cost center has been created" [@ds-ks] ข้อความอื่นที่เจอตอนสร้างอยู่ในตารางนี้ เครื่องหมาย & คือที่ที่ระบบใส่ค่าจริง เช่น รหัสหรือวันที่

| ข้อความ | แปลว่า | ทำอย่างไร |
|---|---|---|
| `KS 003` Cost center already exists from & to & | รหัสนี้มีอยู่แล้วในช่วงวันที่ที่ใส่ | เปิด `KS03` ดูว่าใครสร้างไว้และใช้ทำอะไร |
| `KS 071` Area & is not contained in hierarchy & | กลุ่มที่ใส่ไม่ได้อยู่ใต้ TCAB | เลือกกลุ่มจากปุ่มค้นหา ถ้ายังไม่มีกลุ่ม เพิ่มใน `KSH2` ก่อน |
| `KS 073` Specify a company code | ช่อง Company Code ว่าง | ใส่ 1000 |
| `KS 096` Profit Center Accounting active but no profit center specified (CCtr &1) | ช่อง Profit Center ว่าง เป็นแค่คำเตือน | ใส่ให้ครบ อย่ากดผ่าน |
| `KS 150` Profit center & is not defined for the complete period | Profit center ใช้ได้ไม่ครบช่วงของ 1090 | ดูวันที่ใน `KE53` แล้วต่อช่วงวันที่ก่อน (บทที่ 15) |

## ขั้นที่ 4 เตรียม cost element ใน FS00

1090 บอกว่าต้นทุนอยู่ที่ใคร ส่วน cost element บอกว่าเป็นค่าอะไร ใน 1605 cost element เป็นบัญชี G/L จึงดูและสร้างที่ `FS00` ที่เดียว [@help-f9acc253] บัญชีหนึ่งตัวมีข้อมูลสามระดับ คือผังบัญชี company code และ controlling area ระดับสุดท้ายมีเฉพาะบัญชีที่เป็นต้นทุนหรือรายได้ และเก็บ cost element category ไว้ [@help-38114653]

| บัญชี | G/L account type | Category | ใครใส่เลขบัญชี | ใช้ที่ |
|---|---|---|---|---|
| 5450100 Electricity | Primary Costs or Revenue | 01 | คนคีย์ใส่เองใน FI | ค่าไฟทุกเดือน |
| 5400100 Cleaning | Primary Costs or Revenue | 01 | คนคีย์ใส่เองใน FI | ค่าทำความสะอาด |
| 9420100 Assessment office | Secondary Costs | 42 | ระบบใส่ให้ตอนปันส่วน | บทที่ 8 |
| 9430200 Maintenance hours | Secondary Costs | 43 | ระบบใส่ให้ตอนโอนชั่วโมง | บทที่ 9 |
| 9500100 Order settlement | Secondary Costs | 21 | ระบบใส่ให้ตอนปิดยอด | บทที่ 6 |

บัญชีต้นทุนหลัก (primary) คนคีย์พิมพ์เลขบัญชีลงรายการได้ตรง ๆ ส่วนบัญชีต้นทุนรอง (secondary) ระบบเป็นคนหาให้เท่านั้น [@help-8f0ad553] ถ้ามีคนพิมพ์ 9420100 ในใบแจ้งหนี้ ข้อความที่บอกเรื่องนี้คือ `KI 237` "Cost element &/& is defined as a secondary cost element" [@ds-ki]

::: note คนที่มาจาก ECC
`KA01` กับ `KA06` ยังอยู่ในเมนู แต่พาไปที่ `FS00` ใน 1605 cost element ไม่มีช่วงวันที่แล้ว ลบไม่ได้ และเก็บ cost center ตั้งต้นไว้ในตัวไม่ได้ ค่าตั้งต้นย้ายไปอยู่ที่ `OKB9` สิทธิ์ที่ใช้ก็เปลี่ยนเป็นสิทธิ์ของบัญชี G/L [@help-276e8854]
:::

ค่าไฟกับค่าทำความสะอาดของ 1090 จะแบ่งด้วยวิธี distribution ซึ่งพาบัญชีเดิมไปให้ผู้รับ [@help-7e75cf53] จึงไม่ต้องมีบัญชีใหม่ แต่ค่าสำนักงานของ 1040 จะแบ่งด้วยวิธี assessment ซึ่งยุบค่าใช้จ่ายทุกอย่างเป็นบัญชีต้นทุนรองตัวเดียว [@help-e90dd153] ตัวนั้นคือ 9420100 เข้า `FS00` ใส่เลขบัญชีกับ company code แล้วสร้างบัญชี ถ้าผังบัญชีเป็นของฝ่ายบัญชี ส่งค่าในรูปข้างล่างให้เขาสร้าง

ช่อง category อยู่ในแท็บ Control Data [@help-8196ebe2-s4] แต่ทีม SAP จัดแท็บของ `FS00` ใหม่ได้ [@help-9143d153] จอของคุณอาจไม่เหมือนรูป ถ้าใส่ category ผิด วันนี้จะยังไม่มีใครรู้ น่าจะไปเจอตอนสร้าง **cycle** คือชุดกติกาการแบ่ง (บทที่ 8) ข้อความที่บอกเรื่องนี้คือ `GA 043` "Cost element & is not an assessment cost element" [@ds-ga] พอบัญชีมีรายการแล้วก็แก้ category ยาก ข้อความที่กันไว้คือ `FH 610` "Transaction data already exists in CO area '&1' for cost element '&2'" [@ds-fh] จึงต้องตรวจให้ถูกก่อนใช้ครั้งแรก

```sapgui
id: ch02-fs00
caption: FS00 บัญชี 9420100 แท็บ Control Data ค่าที่ต้องถูกตั้งแต่แรกคือ category 42
tcode: FS00
title: "Create G/L Account Centrally"
menu: [G/L Account, Edit, Goto, Extras, Environment, Settings, System, Help]
head:
  - rows:
      - [{l: G/L Account, v: "9420100", w: 11, f4: true, d: Assessment office}]
      - [{l: Company Code, v: "1000", w: 5, f4: true, d: "Thai Cabinet Co., Ltd."}]
tabs: [{t: Type/Description, n: 1}, Control Data, Create/bank/interest, Key word/translation, Information]
active: 1
body:
  - group: Account control in company code
    rows:
      - [{l: Account currency, v: THB, w: 5}]
  - group: Account settings in controlling area
    rows:
      - [{l: Controlling Area, v: "1000", w: 5, ro: true, d: Thai Cabinet}]
      - [{l: CElem category, v: "42", w: 3, f4: true, d: Assessment, n: 2}]
      - [{cb: false, l: Record Quantity, n: 3}]
notes:
  - "แท็บแรกเลือก G/L account type เป็น Secondary Costs แล้วใส่ชื่อบัญชีกับ account group"
  - "ตัวกำหนดว่าบัญชีนี้ใช้กับงานไหนของ CO เก็บที่ `CSKB-KATYP`"
  - "เตือนเมื่อลงรายการโดยไม่มีปริมาณ บัญชีปันส่วนไม่มีปริมาณ จึงไม่ติ๊ก"
```

## ขั้นที่ 5 สร้างกลุ่มผู้รับ OFFICE-RCV

การแบ่งค่าสำนักงานต้องบอกระบบว่าใครเป็นผู้รับ ผู้รับคือ 1010, 1020, 1030 และ 1050 ซึ่งกระจายอยู่สามกลุ่มของลำดับชั้นมาตรฐาน จึงสร้างกลุ่มทางเลือกขึ้นมาใหม่ cost center หนึ่งตัวอยู่ในกลุ่มแบบนี้ได้ไม่จำกัด [@help-512ec653] พิมพ์ `KSH1` ใส่ชื่อกลุ่ม แล้วกด Hierarchy [@help-810ad553] กลุ่มผู้รับค่าไฟและค่าทำความสะอาดคือ RAYONG-RCV (1010, 1020, 1040, 1050) สร้างแบบเดียวกัน

```sapgui
id: ch02-ksh1
caption: KSH1 กลุ่ม OFFICE-RCV ใส่ผู้รับทีละตัว ไม่ใส่เป็นช่วง
tcode: KSH1
title: "Create Cost Center Group: Structure"
menu: [Group, Edit, Goto, Extras, Environment, System, Help]
apptb: [Same level, Lower level, {t: Insert cost center, n: 1}]
body:
  - tree:
      - {t: "OFFICE-RCV  Receivers of office assessment", n: 2}
      - {t: "1010  Production", i: 1, leaf: true, n: 3}
      - {t: "1020  Maintenance", i: 1, leaf: true}
      - {t: "1030  Bangna warehouse", i: 1, leaf: true}
      - {t: "1050  Sales and marketing", i: 1, leaf: true}
notes:
  - "วางเคอร์เซอร์ที่ชื่อกลุ่มแล้วกด ระบบเปิดช่อง From-value กับ To-value ให้ใส่รหัส [@help-810ad553]"
  - "ชื่อและคำอธิบายกลุ่ม เก็บที่ `SETHEADER-SETNAME`"
  - "ผู้รับหนึ่งตัวหนึ่งบรรทัด เก็บที่ `SETLEAF-VALFROM` กับ `SETLEAF-VALTO`"
```

ไม่มี 1040 เพราะเป็นผู้ส่ง และไม่มี 1090 เพราะปันออกหมดไปก่อนแล้ว ระบบรับช่วง 1010 ถึง 1030 ในบรรทัดเดียวได้ แต่ถ้าวันหลังมีคนสร้าง 1025 ตัวใหม่จะกลายเป็นผู้รับไปเองโดยไม่มีใครรู้ ใส่ทีละตัวจึงปลอดภัยกว่า

## ขั้นที่ 6 สร้างตัวเลขที่ใช้แบ่ง

ตัวเลขที่ไม่ใช่เงินแต่ใช้เป็นฐานแบ่งต้นทุน เช่น พื้นที่หรือจำนวนคน เรียกว่า **statistical key figure** [@help-6186d253] ต้องมีทะเบียนก่อน จึงจะคีย์ปริมาณของแต่ละหน่วยงานได้ พิมพ์ `KK01` ใส่รหัส SQM

```sapgui
id: ch02-kk01
caption: KK01 สร้าง SQM พื้นที่เป็นค่าคงที่ จึงเลือก Fixed values
tcode: KK01
title: "Create Statistical Key Figure: Master Data"
body:
  - rows:
      - [{l: Stat. key figure, v: SQM, w: 7, ro: true}, {l: Controlling Area, v: "1000", w: 5, ro: true}]
  - group: Basic data
    rows:
      - [{l: Name, v: Floor area, w: 21}]
      - [{l: Stat. key fig. unit, v: M2, w: 4, f4: true, d: Square meter, n: 1}]
      - [{t: Key figure category}, {rb: true, l: Fixed values, n: 2}, {rb: false, l: Totals values, n: 3}]
notes:
  - "หน่วยนับ เก็บที่ `TKA03-MSEHI`"
  - "คีย์ครั้งเดียว ค่าคงไปถึงงวดสุดท้ายของปี หรือจนกว่าจะคีย์ค่าใหม่ [@help-6186d253] เก็บที่ `TKA03-GRTYP` ค่า 1"
  - "นับเฉพาะงวดที่คีย์ เช่น จำนวนครั้งที่โทร เก็บเป็นค่า 2"
```

| รหัส | ชื่อ | หน่วย | แบบ | ใช้แบ่ง | ใครให้ตัวเลข |
|---|---|---|---|---|---|
| SQM | Floor area | M2 | Fixed values | ค่าไฟและค่าทำความสะอาดของ 1090 | หัวหน้าฝ่ายซ่อมบำรุง จากผังอาคาร |
| EMP | Headcount | PRS | Fixed values | ค่าสำนักงานของ 1040 | ฝ่ายบุคคล |

Fixed values อยู่ได้แค่ปีบัญชีเดียว ต้นปีต้องคีย์ใหม่ [@help-6186d253] อย่าเปลี่ยนหน่วยหรือแบบกลางปี เพราะจะเทียบกับงวดก่อนไม่ได้ [@help-d90ad553] ขั้นนี้ได้แค่ทะเบียน ปริมาณจริงคีย์ใน `KB31N` (บทที่ 8) แผนคีย์ใน `KP46` (บทที่ 5)

## ขั้นที่ 7 สร้าง activity type REPAIR

งานที่ cost center ทำแล้วนับเป็นหน่วยได้เรียกว่า **activity type** [@help-bc0ad553] ฝ่ายซ่อมบำรุงคิดค่าซ่อมเป็นชั่วโมงจึงต้องมีหนึ่งตัว สร้างบัญชี 9430200 category 43 ใน `FS00` ก่อน [@help-d40ad553] แล้วพิมพ์ `KL01` ใส่ REPAIR ช่วงวันที่เดียวกับ 1090 ชื่อ Maintenance hours

| ช่องใน `KL01` | ฟิลด์ | ใส่ | เหตุผล |
|---|---|---|---|
| Activity Unit | `CSLA-LEINH` | H | นับเป็นชั่วโมง |
| CCtr categories | `CSLA-KSTTY` | H | ใช้ได้เฉพาะหน่วยงานบริการ 1020 ต้องเป็น H ด้วย ถ้าให้ใช้ได้ทุกแบบใส่ * [@ds-kstty] |
| ATyp category | `CSLA-LATYP` | 1 | คีย์ชั่วโมงและโอนด้วยมือทีละงาน [@help-fef3d353] |
| Allocation cost elem | `CSLA-VKSTA` | 9430200 | บัญชีที่ใช้โอน ถ้าไม่ใช่ category 43 จะเจอ `KS 063` "Cost element & is not an allocation cost element (type = 43)" [@ds-ks] |
| Price indicator | `CSLA-TARKZ` | 1 | ให้ระบบคำนวณราคาจากแผน [@help-c60ad553] |

ค่าสามช่องล่างเป็นแค่ค่าตั้งต้น ตอนโอนจริงระบบใช้ค่าที่อยู่ในแผนของ activity type [@help-5d2ec653] ราคาต่อชั่วโมงจึงไปคิดกันในบทที่ 5 ส่วนช่อง actual price indicator ของ REPAIR เว้นว่าง เพราะบริษัทตัวอย่างคิดค่าซ่อมด้วยราคาแผนอย่างเดียว (บทที่ 9) LABOR กับ SETUP ของฝ่ายผลิตมีอยู่แล้ว

## ทดสอบก่อนบอกคนอื่น

ข้อ 1 ถึง 3 ทำได้วันนี้ ถ้าผ่านแล้วค่อยส่งรหัสให้บัญชีเจ้าหนี้ ข้อ 4 กับ 5 ทำเช้าวันจันทร์ที่ 04.01.2027 ซึ่งเป็นวันทำการแรกของปี ก่อนใบแจ้งหนี้ใบแรกจะเข้ามา ข้อ 3 ถึง 5 ใช้ `FB50` สองบรรทัด เดบิต 5400100 ที่ 1090 เครดิต 5400100 ที่ 1040 สมมติยอด 100.00 แล้วกด Simulate (คู่มือ SAP FI บทที่ 3) ไม่กด Post จึงไม่เกิดเอกสาร

| ข้อ | ลอง | ควรเห็น | ถ้าไม่ใช่ |
|---|---|---|---|
| 1 | `KS03` ใส่ 1090 | ค่าทุกช่องตามที่ตั้งใจ | แก้ใน `KS02` วันนี้ยังง่าย เพราะไม่มีรายการ |
| 2 | `KSH3` กลุ่ม TCAB | 1090 อยู่ใต้ TCAB-ADM | เปลี่ยน Hierarchy Area |
| 3 | Simulate ลงวันที่ 22.12.2026 | ไม่ผ่าน ได้ `KI 161` | ถ้าผ่าน แปลว่าใส่วันเริ่มผิด |
| 4 | Simulate ลงวันที่ 04.01.2027 | ผ่าน | เทียบข้อความกับตารางถัดไป |
| 5 | ข้อ 4 แต่ลบ 1090 ออกจากบรรทัดเดบิต | ไม่ผ่าน ได้ `KI 235` | บัญชีผิดชนิด หรือ `OKB9` เติมผู้รับให้เอง |

ข้อความที่คนลงบัญชีจะเจอถ้าทะเบียนยังไม่พร้อม [@ds-ki] ในตัวอย่าง & สองตัวแรกคือ 1000/1090

| ข้อความ | แปลว่า | ทำอย่างไร |
|---|---|---|
| `KI 161` Cost center &/& does not exist on &. | รหัสนี้ไม่มีในวันที่ลงบัญชี | ดูช่วงวันที่ใน `KS03` เทียบกับ Posting Date |
| `KI 170` Cost center &1/&2 locked for primary postings at this time | ติ๊ก Actual primary costs ไว้ | ถามคนล็อกก่อนปลดใน `KS02` แท็บ Control |
| `KI 172` Cost center &1/&2 is locked for secondary postings at this time | ผู้รับตัวนี้ติ๊ก Actual secondary costs ไว้ | เจอตอนปันส่วน ถามเจ้าของทะเบียนก่อนปลด แล้วรันใหม่ |
| `KI 223` Cost center &/& can only be assigned to in company code & | ใช้ cost center ของบริษัทอื่น | ใช้ตัวที่เป็นของ company code ในเอกสาร |
| `KI 235` Account & requires an assignment to a CO object | บัญชีเป็น cost element แต่ไม่มีผู้รับต้นทุน | ใส่ cost center หรือเลขใบสั่งงาน |

## ผลที่จะเห็นเมื่อใช้จริง

1090 พร้อมแล้ว แต่ยังไม่มีเงินอยู่ในนั้นสักบาท ผลจะเห็นเมื่อปิดงวด ตารางนี้ใช้ค่าไฟ 44,000.00 กับค่าทำความสะอาด 20,000.00 ของเดือนมีนาคม 2027 แบ่งตามพื้นที่ 4,000 ตารางเมตร คอลัมน์สุดท้ายสมมติว่ายังลงแบบเดือนธันวาคม คือค่าไฟอยู่ที่ 1010 ทั้งก้อน และย้ายค่าทำความสะอาด 5,000.00 จาก 1040 ไป 1010 ด้วยมือ

| Cost center | พื้นที่ (M2) | ค่าไฟ | ค่าทำความสะอาด | รวม | ถ้ายังทำแบบเดิม |
|---|---:|---:|---:|---:|---:|
| 1010 ฝ่ายผลิต | 3,200 | 35,200.00 | 16,000.00 | 51,200.00 | 49,000.00 |
| 1020 ฝ่ายซ่อมบำรุง | 200 | 2,200.00 | 1,000.00 | 3,200.00 | 0.00 |
| 1040 สำนักงาน | 400 | 4,400.00 | 2,000.00 | 6,400.00 | 15,000.00 |
| 1050 ฝ่ายขายและการตลาด | 200 | 2,200.00 | 1,000.00 | 3,200.00 | 0.00 |
| **รวม** | **4,000** | **44,000.00** | **20,000.00** | **64,000.00** | **64,000.00** |

ผู้จัดการฝ่ายผลิตขอให้เอาค่าไฟของคนอื่นออก แต่ยอดรวมของเขากลับสูงขึ้น 2,200.00 ค่าไฟลดจาก 44,000.00 เหลือ 35,200.00 จริง แต่ค่าทำความสะอาดเพิ่มจาก 5,000.00 เป็น 16,000.00 เพราะฝ่ายผลิตใช้พื้นที่ 80% ของไซต์ บอกเขาก่อนถึงวันปิดงวด ดีกว่าให้ไปเจอเองในรายงาน ยอดรวม 64,000.00 เท่าเดิม กำไรของบริษัทจึงไม่ขยับเพราะเรื่องนี้ สิ่งที่เปลี่ยนคือใครต้องตอบเรื่องยอด

คลังบางนา 1030 ไม่อยู่ในตาราง เพราะมีมิเตอร์ของตัวเอง ค่าไฟของที่นั่นลงที่ 1030 ตรงเหมือนเดิม ค่าเสื่อมราคาของอาคารโรงงานก็ยังอยู่ที่ 1010 ตามทะเบียนสินทรัพย์ บทนี้ย้ายแค่สองค่าใช้จ่าย

ก่อนวันที่ 01.01.2027 ให้แจ้งบัญชีเจ้าหนี้ว่าใบแจ้งหนี้แบบไหนใช้ 1090 และไล่ดูที่ที่จำรหัสเดิมไว้ ได้แก่ ค่าตั้งต้นใน `OKB9` ต้นแบบรายการประจำใน `FBD1` และใบสั่งซื้อค่าบริการที่ยังเปิดอยู่

::: case ค่าไฟเดือนธันวาคมที่มาถึงเดือนมกราคม ยังต้องลงที่ 1010
สิ้นเดือนธันวาคมบัญชีตั้งค้างจ่ายค่าไฟ 42,000.00 ที่ 1010 แล้วกลับรายการที่ 1010 ในวันที่ 01.01.2027 (คู่มือ SAP FI บทที่ 17) บิลจริง 43,200.00 มาถึงวันที่ 12.01.2027 ตอนนั้น 1090 ใช้ได้แล้ว คนคีย์จึงมักใส่ 1090

ถ้าใส่อย่างนั้น 1010 จะเหลือค่าไฟติดลบ 42,000.00 ส่วน 1090 จะได้ค่าไฟของปีก่อนไปปันให้ทุกหน่วยงาน บิลใบนี้ต้องลง 1010 ให้หักกับยอดที่กลับรายการ เหลือ 1,200.00 บิลของเดือนมกราคมเป็นต้นไปจึงใช้ 1090
:::

## แก้ทีหลังได้แค่ไหน

SAP กำหนดไว้ตายตัวว่าช่องไหนเปลี่ยนค่าได้ถี่แค่ไหน [@help-790ad553; @help-ab0ad553] ช่วงวันที่ที่ใส่ต้องตรงตามนั้น

| ช่อง | เริ่มค่าใหม่ได้เมื่อไร | ต้องรู้ก่อนแก้ | ช่วงไม่ตรงจะเจอ [@ds-ks] |
|---|---|---|---|
| Name, Person Responsible, Cost Center Category, ช่องล็อก | วันไหนก็ได้ | ค่าเก่าเก็บแยกตามช่วงวันที่เฉพาะช่องที่ทีม SAP เลือกไว้ใน `OKEG` ช่องอื่นถูกทับทั้งช่วง | |
| Profit Center | ต้นงวด | งวดที่เริ่มค่าใหม่ต้องยังไม่มีรายการ ปลอดภัยที่สุดคือต้นปี ต้นทุนที่ลงไปแล้วไม่ย้ายตาม เงื่อนไขของการเปลี่ยนกลางปีอยู่ในบทที่ 15 | `KS 028` Change interval must be on posting period limit |
| Company Code, Business Area | ต้นปีบัญชี | ปีนั้นต้องยังไม่มียอดจริง และ cost center ไม่ผูกกับสินทรัพย์หรือ work center | `KS 021` Change interval must be set to year end |
| Currency | ต้นปีบัญชี | ต้องไม่มีทั้งแผนและยอดจริง [@help-7e9c0152] | `KS 021` เหมือนกัน |
| Hierarchy Area | เปลี่ยนทีเดียวทั้งอายุ | รายงานของงวดเก่าเปลี่ยนตามไปด้วย [@help-5a2ec653] | `KS 042` Change range must cover complete existence period |

ถ้าช่วงถูกแล้วแต่มีรายการอยู่ก่อน อาจเจอ `KS 134` "Field change &1 is not possible (transaction data already exists)" ให้เลื่อนวันเริ่มไปงวดหรือปีที่ยังว่าง

ทะเบียนหนึ่งตัวแบ่งเป็นหลายช่วงวันที่ได้ แต่ละช่วงเรียกว่า **analysis period** สมมติว่าตั้งแต่ 01.07.2027 คนดูแล 1090 เปลี่ยนเป็นผู้จัดการสำนักงาน และช่อง Person Responsible ถูกเลือกไว้ใน `OKEG` แล้ว ทำอย่างนี้ [@help-3df20852]

1. เปิด `KS02` ใส่ 1090 แล้วกด Master Data
2. เลือก Edit > Analysis Period แล้ว Other Period ใส่ 01.07.2027 ถึง 31.12.9999
3. แก้ชื่อตำแหน่ง แล้วบันทึก

ทะเบียนจะมีสองช่วง ถึง 30.06.2027 เป็นคนเดิม หลังจากนั้นเป็นคนใหม่ เปิด `KS02` ครั้งต่อไประบบจะถามก่อนว่าจะแก้ช่วงไหน ถ้าเลือกทั้งสองช่วง ช่องที่ค่าไม่เท่ากันจะขึ้นเครื่องหมาย + แทนค่า [@help-3df20852] ใครแก้อะไรเมื่อไรดูได้ที่ Environment > Change documents [@help-790ad553]

## ทำผิดแล้วแก้อย่างไร

| ผิดอะไร | แก้ด้วย | ระวัง |
|---|---|---|
| สร้างรหัสผิด ยังไม่มีใครใช้ | `KS04` ลบ รัน Test run ก่อน | ต้องไม่มีทั้งรายการและแผน [@help-590ad553] |
| เลิกใช้ แต่มีรายการไปแล้ว | `KS02` ล็อก Actual primary costs | ปันยอดที่ค้างออกให้หมดก่อนล็อก (บทที่ 4) แล้วเอาออกจากกลุ่มผู้รับ |
| ใส่กลุ่มผิด | `KS02` แก้ Hierarchy Area ทั้งอายุ | ยอดของกลุ่มในรายงานเก่าจะเปลี่ยนด้วย |
| ใส่ profit center ผิด มีรายการแล้ว | `KS02` เริ่มค่าใหม่ที่ต้นงวดที่ยังว่าง | เงื่อนไขและวิธีแก้ยอดเก่าอยู่ในบทที่ 15 |
| SQM ผิดแบบหรือผิดหน่วย คีย์ปริมาณแล้ว | สร้างตัวใหม่ตอนขึ้นปี | แก้ตัวเดิมจะเจอ `KS 309` "You cannot change key figure & as there are dependent records" |
| ผู้รับใน OFFICE-RCV เกินหรือขาด | `KSH2` แก้กลุ่ม แล้วรันปันส่วนของงวดนั้นใหม่ (บทที่ 8) | กลุ่มไม่มีวันที่ ค่าใหม่มีผลกับทุกงวดที่รันหลังจากนี้ |

::: s4 S/4HANA รุ่นเต็ม
`KS01` กับ `KS02` ยังใช้ได้ [@help-866bd053-s4] และมีแอป Manage Cost Centers ใน Fiori ที่สร้าง แก้ และเพิ่มช่วงวันที่ของ cost center ได้ [@help-eedd2fb1-s4] กติกาว่าช่องไหนแก้ได้เมื่อไรเหมือนกับ 1605 [@help-790ad553-s4]
:::

::: dev ตารางที่อยู่เบื้องหลัง
- `CSKS` หนึ่งแถวต่อหนึ่ง analysis period key คือ `CSKS-KOKRS`, `CSKS-KOSTL` และ `CSKS-DATBI` [@ds-csks] อ่านโดยไม่ใส่วันที่จะได้หลายแถว ให้กรอง DATAB <= วันที่ <= DATBI ชื่ออยู่ใน `CSKT` แยกตามภาษา
- กลุ่ม: `SETHEADER` ชื่อกลุ่ม · `SETNODE` กลุ่มย่อย · `SETLEAF` รหัสในกลุ่ม ของ cost center ใช้ SETCLASS 0101 [@ds-setclass] และ SUBCLASS เป็น controlling area อ่านทั้งกลุ่มด้วย `G_SET_GET_ALL_VALUES`
- บัญชี: `SKA1` ระดับผังบัญชี · `SKB1` ระดับ company code · `CSKB` ระดับ controlling area ซึ่งเก็บ `CSKB-KATYP`
- สร้างทีละมาก: `BAPI_COSTCENTER_CREATEMULTIPLE` รันด้วย TESTRUN ก่อน
:::

::: check ก่อนบันทึก cost center ใหม่
- วันเริ่มเป็นต้นงวด ถ้าเป็นไปได้เป็นต้นปี และวันสิ้นสุดเป็น 31.12.9999
- Person Responsible เป็นชื่อตำแหน่ง และเจ้าของตำแหน่งรู้ตัวแล้ว
- Hierarchy Area เป็นกลุ่มของคนที่ควรเห็นยอดก่อนปันส่วน
- Company code, profit center และช่องล็อกถูก
- บัญชีต้นทุนรองมี category ตรงกับงาน 42 สำหรับ assessment และ 43 สำหรับ activity
- บอกบัญชีเจ้าหนี้แล้วว่าเริ่มใช้กับค่าใช้จ่ายของเดือนไหน
:::
