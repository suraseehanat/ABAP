# Exit, BAdI และ validation

บ่ายวันอังคารที่ 7 มีนาคม 2028 บัญชีเจ้าหนี้คีย์ใบแจ้งหนี้ค่าขนส่งใน `FB60` แล้วลงไม่ได้ จอขึ้นว่าบัญชีค่าขนส่งต้องมี internal order (ใบสั่งงานภายในที่ใช้เก็บต้นทุน) ทั้งที่ใบของเดือนกุมภาพันธ์คีย์เหมือนกันทุกช่องแล้วผ่าน ถามทั้งแผนกไม่มีใครรู้จักกฎนี้ และ `FB60` เป็นโปรแกรมของ SAP ไม่ใช่โปรแกรม Z ที่คุณรับมา

บทนี้ตามข้อความหนึ่งข้อความกลับไปจนเจอบรรทัดที่สั่ง แก้กฎโดยไม่ปล่อยของที่ต้องกันให้หลุด แล้วเจอข้อความที่สองในวันเดียวกันซึ่งซ่อนอยู่คนละแบบ จบด้วยแผนที่ว่าโค้ดกับกฎของบริษัทฝังอยู่ในงานมาตรฐานได้กี่ที่ และรายการที่บอกว่าตอนนี้อะไรเปิดอยู่บ้าง

ชื่อผู้ขาย เลขบัญชี ยอดเงิน ข้อความที่ขึ้นต้นด้วย ZFI และโค้ดในบทนี้สมมติขึ้นทั้งหมด ผล test กับรายการท้ายบทมาจากการรันโค้ดชุดนี้นอก SAP ส่วนหน้าตาของจอวาดจากเอกสาร

## อ่านข้อความให้ได้ class กับเลข

```sapgui
id: ch13-fb60
caption: FB60 ของใบ RH-7103-002 กด Enter แล้วข้อความขึ้นที่แถบล่าง
tcode: FB60
sys: S4P (1) 300
title: "Enter Vendor Invoice: Company Code 1000"
menu: [Document, Edit, Goto, Extras, Settings, Environment, System, Help]
apptb: [Tree on, Company Code, Hold, Simulate, Park, Editing options]
tabs: [Basic data, Payment, Details, Tax, Withholding tax, Notes]
active: 0
body:
  - rows:
      - [{l: Vendor, v: "100022", w: 11, f4: true, d: Rayong Haulage}]
      - [{l: Invoice date, v: 03.03.2028, w: 11}, {l: Reference, v: RH-7103-002, w: 17}]
      - [{l: Posting Date, v: 07.03.2028, w: 11, n: 1}]
      - [{l: Amount, v: "7,800.00", w: 14, d: THB}]
  - table:
      cols: [{h: G/L acct, w: 9}, {h: Short text, w: 16}, {h: D/C, w: 7}, {h: Amount in doc.curr., w: 17, r: true}, {h: Cost center, w: 11}, {h: Order, w: 10}]
      rows:
        - {c: ["5460100", Freight, Debit, "7,800.00", {v: "1010", n: 2}, {v: "", n: 3}], sel: true}
status: {k: E, t: "Freight account 0005460100 needs an internal order", n: 4}
notes:
  - "ต่างจากใบของเดือนกุมภาพันธ์ตรงนี้ที่เดียว จดไว้ก่อน"
  - "ฝ่ายผลิต ผู้ขายรายนี้ลง cost center นี้มาตลอด"
  - "ช่องที่ข้อความบังคับให้ใส่ ไม่เคยมีใครใส่"
  - "ดับเบิลคลิกเพื่อเปิดคำอธิบาย เลขข้อความคือ ZFI021"
```

อย่าค้นจากถ้อยคำ เพราะเปลี่ยนตามภาษาที่ logon และมีค่าจริงแทรกอยู่ ให้จดสองส่วนจากคำอธิบาย คือ **message class** ซึ่งเป็นชื่อกลุ่มข้อความ กับเลขสามหลัก ZFI021 คือ class ZFI เลข 021 ข้อความทุกตัวของระบบเก็บด้วยคู่นี้ [@help-d1801b3e]

Class ที่ขึ้นต้นด้วย Z หรือ Y บริษัทสร้างเอง คนที่สั่งให้ขึ้นก็เป็นโค้ดหรือกฎของบริษัท ถ้าเป็นชื่ออื่น เช่น F5 หรือ M8 ให้อ่านคำอธิบายก่อน ส่วนใหญ่เป็นกฎของ SAP เอง แต่โค้ดของบริษัทก็ยืมข้อความของ SAP มาใช้ได้ ถ้าคำอธิบายไม่เข้ากับเรื่องที่เจอ ให้ไล่ด้วยวิธีเดียวกัน

ระหว่างที่ไล่ บอกบัญชีเจ้าหนี้ให้พักใบนี้ไว้ ใบครบกำหนดจ่าย 17.03.2028 จึงยังมีเวลา ถ้าไม่บอก คนคีย์จะหาทางให้ผ่านเอง ใส่เลขใบสั่งงานอะไรก็ได้ที่ระบบรับ ต้นทุนก็ไปโผล่ในงานที่ไม่เกี่ยว

## ใครสั่งให้ข้อความนี้ขึ้น

มีสามทาง เริ่มจากทางที่เร็วที่สุด

```flow
id: ch13-path
caption: จากเลขข้อความไปหาคนสั่ง สองข้อความในบทนี้จบคนละทาง
colW: 156
gapX: 80
gapY: 46
nodes:
  - {id: a, at: [0, 0], t: "ข้อความบนจอ", s: "class ขึ้นต้นด้วย\nZ หรือ Y", k: start}
  - {id: b, at: [1, 0], t: "1 SE91", s: "where-used\nหาคำสั่งในโค้ด", k: sap}
  - {id: c, at: [2, 0], t: "2 GGB4", s: "message usage\nหากฎใน GGB0", k: sap}
  - {id: d, at: [3, 0], t: "3 Debugger", s: "หยุดที่คำสั่ง\nMESSAGE", k: warn}
  - {id: b1, at: [1, 1], t: "โค้ด", s: "BAdI exit include\nZFI 034 จบตรงนี้", k: doc}
  - {id: c1, at: [2, 1], t: "Validation", s: "กฎใน customizing\nZFI 021 จบตรงนี้", k: fi}
  - {id: d1, at: [3, 1], t: "Stack", s: "ชื่อโปรแกรมบอก\nว่าเป็นของใคร", k: doc}
edges:
  - [a, b]
  - [b, c, ไม่เจอ]
  - [c, d, ไม่เจอ]
  - [b, b1, เจอ, {o: b, i: t}]
  - [c, c1, เจอ, {o: b, i: t}]
  - [d, d1, "", {o: b, i: t}]
```

**ทางที่ 1 ค้นว่าโปรแกรมไหนใช้ข้อความนี้** เปิด `SE91` ใส่ class ZFI กับเลข 021 วางเคอร์เซอร์ที่ข้อความ แล้วเลือก Utilities > Where-used list [@help-d18019b3] ถ้าได้ชื่อโปรแกรมก็เปิดบรรทัดนั้นเลย ข้อความ 021 ได้รายการว่าง

**ทางที่ 2 ค้นใน validation** รายการว่างแปลว่าไม่มีโค้ดบรรทัดไหนเขียน 021 ไว้ตรง ๆ แต่กฎแบบ **validation** ไม่ใช่โค้ด คนตั้งกรอกเงื่อนไขกับเลขข้อความไว้ใน `GGB0` แล้วระบบเก็บเป็นข้อมูลในตาราง (`GB931-VALMSG` คือเลขข้อความ [@ds-gb931]) where-used ของโปรแกรมจึงมองไม่เห็น

เครื่องมือที่มองเห็นคือ `GGB4` เลือก Edit > Message usage ใส่ ZFI กับ 021 จะได้ชื่อ validation ที่ใช้ข้อความนี้ [@help-c3bed953] ในเรื่องนี้ได้ตัวเดียว คือ ZFI1000

**ทางที่ 3 หยุดตอนข้อความกำลังขึ้น** ใช้เมื่อสองทางแรกว่าง เช่น โค้ดเอาเลขข้อความมาจากตัวแปร เปิด debugger ก่อนกด Enter ใน `FB60` แล้วตั้ง breakpoint ที่คำสั่ง MESSAGE ผ่าน Breakpoints > Create Breakpoint [@help-e6c58564] (วิธีเปิด debugger จากจอที่ค้างอยู่ดูบทที่ 5) พอหยุดแล้วดู call stack ในแท็บ Standard ว่าโปรแกรมไหนเรียกมา [@help-49255e63]

| ชื่อใน Stack | คือ |
|---|---|
| ขึ้นต้นด้วย GBT เช่น GBTAAFID | โค้ดที่ระบบสร้างจาก `GGB0` หรือ `GGB1` AA คือ client 100 FI คือโมดูล ตัวท้าย D คือ validation B คือ substitution [@sup-3361878718] |
| ZCL_IM_ หรือ class ที่ขึ้นต้นด้วย Z | โค้ดใน BAdI |
| EXIT_ ตามด้วยชื่อโปรแกรมของ SAP หรือ include ที่ขึ้นต้นด้วย ZX | customer exit [@sup-3353525722] |
| FORM ที่ขึ้นต้นด้วย USEREXIT | user exit ใน include ของ SAP [@help-bfec07a2] |

## อ่าน validation ไปให้ถึงบรรทัดที่หยุดใบนี้

ถามก่อนว่า ZFI1000 เปิดใช้อยู่ที่ไหน คำตอบอยู่ใน `OB28` คือ company code 1000, callup point 2, activation level 1

**Callup point** คือจังหวะที่ SAP แวะมาตรวจ ใน FI มีสามจังหวะ 1 หัวเอกสาร 2 ทีละบรรทัด 3 ทั้งใบ [@help-d473c253] ส่วนระดับ 0 คือปิด 1 คือเปิด 2 คือเปิดแต่ไม่ตรวจ batch input กฎที่เปิดแล้วมีผลกับใบที่ระบบสร้างเองด้วย เช่น รอบจ่ายเงิน [@ds-img-ob28] กฎที่เขียนพลาดจึงไม่ได้หยุดแค่คนคีย์

```sapgui
id: ch13-ggb0
caption: GGB0 step 003 ของ ZFI1000 จอนี้บอกว่าตรวจบัญชี 5460100 แต่ไม่ได้บอกว่าตรวจอะไร
tcode: GGB0
title: "Display Validation: ZFI1000 - Step 003 - Overview"
menu: [Validation, Edit, Goto, Extras, Environment, System, Help]
body:
  - cols2:
      - - tree:
            - Financial Accounting
            - {t: Document header, i: 1}
            - {t: Line item, i: 1}
            - {t: ZFI1000, i: 2}
            - {t: Step 001, i: 3, leaf: true}
            - {t: Step 002, i: 3, leaf: true}
            - {t: Step 003, i: 3, n: 1}
            - {t: Prerequisite, i: 4, leaf: true}
            - {t: Check, i: 4, leaf: true}
            - {t: Message, i: 4, leaf: true}
      - - group: Prerequisite
          n: 2
          text: "BSEG-HKONT = '0005460100'"
        - group: Check
          n: 3
          text: "U901"
        - group: Message
          rows:
            - [{l: Message type, v: E, w: 3, short: true}, {l: Number, v: "021", w: 4, short: true, d: ZFI}]
            - [{l: Output fields 1, v: BSEG-HKONT, w: 14, short: true, n: 4}]
notes:
  - "ข้อความ 021 อยู่ที่ step นี้ step 001 กับ 002 เป็นกฎเรื่องอื่น"
  - "เข้าเงื่อนไขนี้เท่านั้นจึงตรวจ"
  - "ต้องเป็นจริงจึงผ่าน ถ้าไม่จริงขึ้นข้อความ [@help-d473c253] ตัว U ตามด้วยเลขสามหลักคือ exit ที่บริษัทเขียนเอง [@help-0bacc253]"
  - "ค่าที่ไปแทน & ในข้อความ"
```

ช่อง Check ปกติเป็นสูตรที่อ่านออกทันที แต่ที่นี่เป็นชื่อ exit ต้องตามต่ออีกสองจอ เปิด `GCX2` ดูบรรทัด GBLR ซึ่งเก็บชื่อโปรแกรมรวม exit ของ validation ส่วน GBLS เป็นของ substitution [@ds-img-gcx2] บริษัทตัวอย่างใส่ ZGGBR000 ไว้ ซึ่งคัดลอกมาจากโปรแกรมตัวอย่าง `RGGBR000` ของ SAP [@help-0bacc253] แล้วเปิด ZGGBR000 ใน `SE38` ค้นคำว่า U901

```abap code/ch13/steps/1-before/zggbr000.prog.abap
* U901 Dealer campaign March to May: freight needs an internal order
FORM u901 USING b_result.
  b_result = b_true.
  CHECK bkpf-monat BETWEEN '03' AND '05'.

  IF bseg-aufnr IS INITIAL.
    b_result = b_false.
  ENDIF.
ENDFORM.
```

`BKPF-MONAT` คืองวดบัญชี ไม่มีปีอยู่ในนั้น มีนาคมถึงพฤษภาคม 2027 บริษัทขนตู้ตัวอย่างไปวางตามร้านตัวแทน บัญชีต้นทุนขอให้ค่าขนส่งทุกใบในสามเดือนนั้นใส่ internal order จะได้รู้ว่าแคมเปญใช้เงินไปเท่าไร ตอนนั้นกฎถูก พอมิถุนายนกฎก็เงียบไปเอง ทุกคนเลยคิดว่าหมดอายุ แล้ววันนี้ก็ตื่นขึ้นมาใหม่พร้อมงวด 03 ของปีถัดไป

เงื่อนไขแบบนี้เขียนเป็นสูตรใน `GGB0` ได้ แต่คนเดิมเลือกเขียนเป็นโค้ด เดือนจึงไม่โผล่ให้เห็นบนจอไหนเลย

::: warn ทางลัดที่คนคีย์จะเจอเอง
กฎดูแค่งวด ถ้างวด 2 ยังเปิดอยู่ เปลี่ยน Posting Date เป็น 29.02.2028 ใบนี้จะผ่านกฎทันที แล้วค่าขนส่งของมีนาคมก็ไปอยู่ในกุมภาพันธ์ ถ้าเห็นใบขนส่งลงวันสุดท้ายของเดือนก่อนหลายใบ ให้สงสัยว่ามีกฎอะไรกำลังบังคับอยู่
:::

::: dev สิ่งที่ต้องดูใน FORM ของ exit
- b_result ต้องได้ค่าตั้งแต่บรรทัดแรก CHECK นอก LOOP ออกจาก FORM ทันทีเมื่อเงื่อนไขไม่จริง [@abap-750-check-block] ถ้ายังไม่ได้ตั้งค่าไว้ ผลจะเป็นอะไรก็ไม่รู้
- `BKPF` กับ `BSEG` ประกาศด้วย TABLES ไว้ต้นโปรแกรม ห้ามประกาศใน FORM ไม่อย่างนั้นจะไม่เห็นค่าของใบที่กำลังลง [@help-0bacc253]
- ชื่อ exit ควรอยู่ในรายการของ FORM ชื่อ get_exit_titles ในโปรแกรมเดียวกันด้วย `GGB0` เอารายการนี้ไปให้เลือก ถ้าไม่มีอาจเจอ `GB 308` "User exit & not declared in form pool &" [@ds-gb]
- เลขบัญชีกับ cost center ใน `BSEG` มีศูนย์นำหน้าครบสิบหลัก เทียบกับ 1050 เฉย ๆ จะไม่มีวันตรง
:::

ถ้าอ่านแล้วยังไม่แน่ใจว่าใบติด step ไหน เปิด validation ใน `GGB0` แล้วเลือก Extras > Switch on trace จากนั้นคีย์ใบในอีกหน้าต่าง ระบบจะแสดงกฎพร้อมค่าที่ใช้ตรวจ มีผลเฉพาะ user ที่เปิด [@help-bdbed953]

## แก้กฎโดยไม่ปล่อยของที่ต้องกันให้หลุด

อย่าเพิ่งลบ ถามเจ้าของกฎก่อน บัญชีต้นทุนตอบว่าแคมเปญจบไปแล้ว ค่าขนส่งของฝ่ายผลิต (1010) ไม่ต้องใส่ใบสั่งงานอีก แต่ค่าขนส่งของฝ่ายขายและการตลาด (1050) ต้องใส่ตลอดทั้งปี เพราะเป็นของงานออกบูธเกือบทั้งหมด คำตอบนี้แปลว่ากฎเดิมผิดสองทาง เดือนมีนาคมเข้มเกินไป ส่วนเดือนกรกฎาคมไม่ตรวจเลย

| วิธีแก้ | ผล |
|---|---|
| ตั้ง ZFI1000 เป็นระดับ 0 ใน `OB28` | ใบนี้ผ่าน แต่ step 001 กับ 002 หยุดตรวจไปด้วยทั้งบริษัท |
| ลบ step 003 | ใบนี้ผ่าน แต่ค่าขนส่งของ 1050 ที่ไม่มีใบสั่งงานก็ผ่านหมด |
| เติมปี 2027 ในโค้ด | ได้กฎที่ไม่มีวันทำงานอีก และคนถัดไปต้องอ่านมันต่อ |
| เปลี่ยนเงื่อนไขใน U901 จากงวดเป็น cost center 1050 | ตรงกับที่เจ้าของกฎตอบ แก้บรรทัดเดียว |

ก่อนแก้ เขียน test ให้ครบทั้งสองทาง คือใบที่ต้องผ่าน กับใบที่ต้องหยุด โปรแกรมแบบนี้ทดสอบง่าย เพราะ FORM รับค่าทั้งหมดจาก `BKPF` กับ `BSEG` แค่เติมค่าลงไปแล้วเรียก

```abap code/ch13/src/zggbr000_t99.prog.abap
  METHOD marketing_in_july.
    cl_abap_unit_assert=>assert_equals(
      act = result_of( iv_kostl = '0000001050' iv_monat = '07' )
      exp = b_false ).
  ENDMETHOD.
...
  METHOD result_of.
    CLEAR: bkpf, bseg.
    bkpf-monat = iv_monat.
    bseg-hkont = '0005460100'.
    bseg-kostl = iv_kostl.
    bseg-aufnr = iv_aufnr.
    PERFORM u901 USING rv_result.
  ENDMETHOD.
```

แล้วจึงแก้ ชื่อ exit ที่ `GGB0` แสดงให้เลือกก็เปลี่ยนตาม ไม่อย่างนั้นคนถัดไปจะยังเห็นคำว่า campaign

```abap code/ch13/src/zggbr000.prog.abap
  exits-title = 'Marketing freight needs an internal order'.
...
* U901 Freight of cost center 1050 needs an internal order, all year
FORM u901 USING b_result.
  b_result = b_true.
  CHECK bseg-kostl = '0000001050'.

  IF bseg-aufnr IS INITIAL.
    b_result = b_false.
  ENDIF.
ENDFORM.
```

| Test | ต้องได้ | ก่อนแก้ | หลังแก้ |
|---|---|---|---|
| production_in_february ค่าขนส่งของ 1010 งวด 02 ไม่มีใบสั่งงาน | ผ่านกฎ | ถูก | ถูก |
| production_in_march ใบของวันนี้ | ผ่านกฎ | **ผิด** โดนหยุด | ถูก |
| marketing_in_march ของ 1050 ไม่มีใบสั่งงาน | โดนหยุด | ถูก | ถูก |
| marketing_in_july ของ 1050 งวด 07 | โดนหยุด | **ผิด** หลุดไปได้ | ถูก |
| marketing_with_order ของ 1050 มีใบสั่งงาน | ผ่านกฎ | ถูก | ถูก |

แถวที่สองคือเรื่องที่คนแจ้งเห็น แถวที่สี่ไม่มีใครแจ้ง เพราะกฎที่หลวมไม่ทำให้ใครเดือดร้อน ส่งให้บัญชีต้นทุนดูด้วยว่าค่าขนส่งของ 1050 ตั้งแต่มิถุนายนถึงกุมภาพันธ์มีใบไหนไม่ได้ใส่ใบสั่งงาน

Test คุมแค่ตัว exit ยังไม่ได้คุมเงื่อนไขใน `GGB0` ในระบบทดสอบให้สั่ง Validation > Simulate ใส่ค่าเองหนึ่งรอบ [@help-c0bed953] แล้วให้บัญชีเจ้าหนี้คีย์ใน `FB60` ทั้งใบที่ต้องผ่านและใบที่ต้องหยุด ส่วนใบ RH-7103-002 ตัวจริงยังลงไม่ได้จนกว่าของแก้จะขึ้นระบบจริง

### อะไรไปกับ request ไหน

งานนี้แก้แค่โปรแกรม จึงไปกับ transport request ใบเดียวเหมือนโปรแกรม Z ทั่วไป (บทที่ 15) คือ S4DK900281 แต่ validation ตัวหนึ่งมีของหลายชิ้นที่เดินทางคนละทาง ครั้งหน้าถ้าแก้ชิ้นอื่นต้องรู้ว่าอะไรไม่ไปเอง

| แก้ที่ | ไปอย่างไร |
|---|---|
| เงื่อนไขหรือ step ใน `GGB0` | บันทึกแล้วไม่ไปเอง ต้องสั่ง Validation > Transport ใน `GGB0` [@help-b7bed953] หรือใช้ `GCT9` [@ds-img-gct9] |
| ข้อความใน `SE91` | Workbench request แต่ class ต้องอยู่ใน package ที่ transport ได้ [@help-45bed953] |
| บรรทัดใน `OB28` กับ `GCX2` | เป็นค่าตั้ง ไปกับ customizing request |

::: warn หลัง import validation
- ระบบติ๊กให้เอา set (รายชื่อค่าที่สูตรอ้างถึง) ไปด้วยตั้งแต่แรก ถ้าระบบจริงดูแล set เอง ค่าจะถูกทับ [@sup-3361880664]
- ลงบัญชีแล้วขึ้น `GB 102` "Rule & not found" แปลว่ากฎยังไม่ทำงาน ให้รัน `RGUGBR00` ตอนที่ไม่มีใครลงบัญชี [@sup-3361880719]
- อย่าแก้ตรงในระบบจริง ระบบสร้างโค้ดใหม่ทุกครั้งที่บันทึก คนที่กำลังลงบัญชีอาจล้มด้วย LOAD_PROGRAM_LOST [@sup-3361878857]
:::

## ข้อความที่สอง คราวนี้อยู่ในโค้ด

สี่โมงเย็นบัญชีเจ้าหนี้โทรมาอีก ใบแจ้งหนี้เหล็กของ 100001 Siam Steel Supply ใน `MIRO` ยอด 114,356.25 ลงไม่ได้ ข้อความคือ ZFI 034 "Vendor &: enter the memo number in the header text" คนแจ้งรู้จักกฎนี้ดี ใบที่เกิน 100,000.00 ต้องใส่เลขบันทึกอนุมัติ ยกเว้นผู้ขายที่มีสัญญารายปี ซึ่ง 100001 มี

`SE91` where-used ของ 034 เจอทันที เป็น class ชื่อ ZCL_IM_FI_INVOICE_CHECK ชื่อขึ้นต้นแบบนี้คือ class ของ **BAdI** (จุดที่ SAP เปิดให้ใส่โค้ดผ่าน interface) และในนั้นมี interface IF_EX_INVOICE_UPDATE

```abap code/ch13/steps/1-before/zcl_im_fi_invoice_check.clas.abap
  METHOD if_ex_invoice_update~change_at_save.
...
*   vendors with a yearly contract need no memo
    APPEND '0000100001' TO lt_contract.
    APPEND '0000100012' TO lt_contract.
    LOOP AT lt_contract INTO lv_lifnr.
      IF lv_lifnr = s_rbkp_new-lifnr.
        EXIT.
      ENDIF.
    ENDLOOP.

    IF s_rbkp_new-rmwwr > 100000 AND s_rbkp_new-bktxt IS INITIAL.
      MESSAGE e034(zfi) WITH s_rbkp_new-lifnr RAISING error_with_message.
    ENDIF.
  ENDMETHOD.
```

100001 อยู่ในรายชื่อ แต่ EXIT ใน LOOP ออกจาก LOOP เท่านั้น แล้วทำงานต่อหลัง ENDLOOP [@abap-750-exit-loop] รายชื่อทั้งก้อนจึงไม่มีผลอะไร ผู้ขายทุกรายถูกตรวจเหมือนกันหมด คนเดิมตั้งใจให้ออกจาก method ซึ่งต้องเป็น RETURN [@abap-750-return]

ที่ไม่มีใครเจอมาก่อนก็เพราะใบก่อน ๆ ของ 100001 ไม่เคยถึงแสน ใบนี้เกินเป็นใบแรก (2,250 KG × 47.50 = 106,875.00 บวก VAT 7,481.25)

### ดูว่า BAdI ตัวไหน และเปิดอยู่ไหม

ชื่อ interface ของ BAdI แบบเดิมคือ IF_EX_ ต่อด้วยชื่อ BAdI ถ้าไม่แน่ใจ ค้นใน `SE16N` ตาราง `SXS_INTER` ด้วย `SXS_INTER-INTER_NAME` จะได้ชื่อ BAdI ที่ `SXS_INTER-EXIT_NAME` [@ds-sxs-inter] ตัวนี้คือ INVOICE_UPDATE ซึ่ง `MIRO` เรียกหลายจังหวะ method CHANGE_AT_SAVE ทำงานตอนบันทึก และปฏิเสธใบได้ด้วย exception ชื่อ ERROR_WITH_MESSAGE [@ds-if-invoice-update]

```sapgui
id: ch13-se19
caption: SE19 ของ ZFI_INVOICE_CHECK ช่องติ๊กขวามือตอบว่าโค้ดนี้วิ่งอยู่หรือไม่
tcode: SE19
title: Enhancement Implementation ZFI_INVOICE_CHECK Display
menu: [Enhancement Implementation, Edit, Goto, Utilities, Environment, System, Help]
tabs: [Properties, History, Technical Details, Enh. Implementation Elements]
active: 3
body:
  - cols2:
      - - tree:
            - {t: BAdI Implementations}
            - {t: ZFI_INVOICE_CHECK, i: 1, n: 1}
            - {t: Implementing Class, i: 2, leaf: true}
      - - rows:
            - [{l: BAdI Implementation, v: ZFI_INVOICE_CHECK, w: 20, ro: true, short: true}]
            - [{l: BAdI Definition, v: INVOICE_UPDATE, w: 20, ro: true, short: true, n: 2}]
            - [{l: Implementing Class, v: ZCL_IM_FI_INVOICE_CHECK, w: 24, ro: true, short: true}]
        - group: Runtime Behavior
          rows:
            - [{cb: true, l: Implementation is active, n: 3}]
            - [{t: Implementation is called}]
notes:
  - "ชื่อ implementation คือชิ้นที่เปิดปิดได้ ส่วน class คือโค้ด"
  - "จุดที่ SAP เปิดไว้ให้"
  - "ไม่ติ๊ก โค้ดยังอยู่ครบแต่ไม่ถูกเรียก [@help-44f518d8]"
```

BAdI มีสองรุ่น **classic** กับ**รุ่นใหม่**ที่อยู่ใน enhancement spot [@help-8ff2e540] และ `SE19` เปิดคนละแบบ ของเดิมหลายตัวรวมทั้ง INVOICE_UPDATE มีในรุ่นใหม่แล้ว [@ds-if-invoice-update] ถ้าเปิดแบบหนึ่งไม่เจอ ให้ลองอีกแบบ

### ย้ายก่อน แล้วค่อยแก้

Method นี้รับค่ามาสิบหกตัว เราใช้ตัวเดียว ถ้าเรียกมาทดสอบทั้ง method ต้องเตรียมให้ครบสิบหก จึงแยกส่วนที่ตัดสินใจออกมาเป็น method ของตัวเองก่อน **โดยยังไม่แก้ EXIT** แบบเดียวกับบทที่ 4 ส่งใบตัวอย่างสี่ใบผ่านของเดิมกับของที่ย้ายแล้ว โดนหยุดสองใบเดียวกัน การย้ายจึงไม่ได้เปลี่ยนอะไร จากนั้นเขียน test ใน Local Test Classes ของ class [@help-556bac6c]

```abap code/ch13/src/zcl_im_fi_invoice_check.clas.testclasses.abap
  METHOD contract_vendor_over_limit.
    cl_abap_unit_assert=>assert_equals(
      act = missing_for( iv_lifnr = '0000100001' iv_rmwwr = '114356.25' )
      exp = abap_false ).
  ENDMETHOD.
```

| Test | ต้องได้ | ก่อนแก้ | หลังแก้ |
|---|---|---|---|
| contract_vendor_over_limit 100001 ยอด 114,356.25 ไม่มีเลขบันทึก | ผ่านกฎ | **ผิด** โดนหยุด | ถูก |
| other_vendor_over_limit 100023 ยอดเดียวกัน ไม่มีเลขบันทึก | โดนหยุด | ถูก | ถูก |
| other_vendor_with_memo ใส่เลขบันทึกแล้ว | ผ่านกฎ | ถูก | ถูก |
| other_vendor_at_limit ยอด 100,000.00 พอดี | ผ่านกฎ | ถูก | ถูก |
| credit_memo_over_limit ใบลดหนี้ | ผ่านกฎ | ถูก | ถูก |

ไม่ผ่านข้อเดียวตรงกับเรื่องที่แจ้ง แก้คำเดียว

```abap code/ch13/src/zcl_im_fi_invoice_check.clas.abap
    IF memo_missing( s_rbkp_new ) = abap_true.
      MESSAGE e034(zfi) WITH s_rbkp_new-lifnr RAISING error_with_message.
    ENDIF.
...
    LOOP AT lt_contract INTO lv_lifnr.
      IF lv_lifnr = is_invoice-lifnr.
        RETURN.
      ENDIF.
    ENDLOOP.
```

ส่งขึ้นด้วย request แยกใบ S4DK900283 ถ้าเรื่องหนึ่งต้องถอย อีกเรื่องจะได้ไม่ถอยตาม

ระหว่างอ่านเจออีกสองเรื่อง อย่าแก้รวมไปในใบนี้ เปิดเป็นใบงานแยก

- **รายชื่อผู้ขายฝังอยู่ในโค้ด** ทำสัญญากับรายใหม่ทีไรต้องแก้โปรแกรม ควรย้ายไปเป็นตารางที่จัดซื้อดูแลเองผ่าน `SM30`
- **100,000 เทียบกับยอดในสกุลของใบ** (`RBKP-RMWWR`) ใบ 5,000 USD จึงผ่านโดยไม่มีใครถาม ต้องถามเจ้าของกฎก่อนว่าอยากให้เทียบเป็นบาทไหม

## แผนที่ โค้ดกับกฎของบริษัทซ่อนได้กี่ที่

สองเรื่องวันนี้อยู่คนละที่ ที่เหลือมีเท่านี้ งานขาย งานต้นทุน และงานผลิตมีรายชื่อ exit ของตัวเองในคู่มือ SD เชื่อมโมดูล บทที่ 11 คู่มือ SAP CO บทที่ 18 และคู่มือ SAP PP บทที่ 18 ตารางนี้ตอบแค่ว่าจะหาเจอได้อย่างไร ที่ดูรายชื่อส่วนใหญ่มาจากหน้ารวมวิธีหา exit ของ SAP [@sup-3353525969]

| แบบ | หน้าตา | ดูรายชื่อที่ | เปิดอยู่ไหม |
|---|---|---|---|
| User exit แบบ include | FORM ชื่อ USEREXIT_ ใน include ของ SAP เช่น `MV45AFZZ` | `SE95` [@help-60d6ba75] | มีโค้ดก็วิ่ง ไม่มีสวิตช์ [@help-bfec07a2] |
| Customer exit | function ชื่อ EXIT_ ที่ข้างในมีแค่ INCLUDE ZX… | `CMOD` หรือ `SE84` หมวด Customer Exits | project ใน `CMOD` ต้อง activate ถ้าไม่ SAP ไม่เรียก [@sup-3353525722] |
| BAdI classic | class ที่มี interface IF_EX_ | `SE84` หมวด Business Add-Ins | `SXC_ATTR-ACTIVE` [@ds-sxc-attr] |
| BAdI รุ่นใหม่ | เหมือนกัน แต่อยู่ใน enhancement implementation | `SE84` หมวด Enhancements | ช่องติ๊กใน[](#fig:ch13-se19) |
| Implicit enhancement | บล็อก ENHANCEMENT … ENDENHANCEMENT ต้นหรือท้าย FORM, FUNCTION, METHOD ของ SAP [@help-29e59441] | `SE84` หมวดเดียวกัน หรือ Enhancement Information System ใน `SE80` | activate แล้ววิ่งเลย |
| BTE | function ของบริษัทที่ผูกกับเหตุการณ์ เช่น 00001030 ตอนลงบัญชี [@help-4f3d0867] | `FIBF` | product ต้องเปิด `TBE24-AKTIV` [@ds-tbe24] |
| Validation และ substitution | กฎใน `GGB0` และ `GGB1` | `OB28` และ `OBBH` [@ds-img-obbh] ของ CO อยู่ `OKC7` และ `OKC9` | activation level |
| Routine | FORM มีเลข 600 ถึง 999 | `VOFM` [@sup-3353523637] | ติ๊ก Active และมีคนใส่เลขไว้ในค่าตั้ง เช่น เงื่อนไขพิมพ์ใบ |
| Transaction variant | ไม่มีโค้ด ช่องหายไป ล็อก หรือมีค่ามาเอง | `SHD0` [@help-bfec0784] | แบบ standard variant มีผลกับทุกคน |
| Workflow | ไม่มีข้อความบนจอ มีงานโผล่ในกล่องของคนอื่นหลังบันทึก | `SWE2` | Type linkage activated [@help-4f3dfe6b] |

แต่ละแบบพังไม่เหมือนกัน

- **User exit แบบ include** เห็นและเปลี่ยนตัวแปรของ SAP ได้ทุกตัว โดยที่ SAP ตรวจให้ไม่ได้ [@help-bfec07a2] และนับเป็นการแก้ของ SAP ตอน upgrade จะถูกทับ ต้องมีคนใส่คืนใน `SPAU` [@help-60d6ba7b]
- **Customer exit** เปิดปิดทั้ง project พร้อมกัน แยกทีละตัวไม่ได้ และต้อง activate ใหม่หลัง transport [@help-c819760d]
- **BAdI** ตัวเดียวอาจมีหลาย implementation ทั้งของ SAP ของประเทศ และของเรา ก่อนโทษโค้ดของเรา ดูว่ามีตัวอื่นวิ่งด้วยไหม
- **Implicit enhancement** เปิด FORM ของ SAP อ่านแล้วอาจไม่เห็น ต้องเลือก Edit > Enhancement Operations > Show Implicit Enhancement Options [@help-29e59441]
- **BTE** มีสองชนิด ชนิดแจ้งเหตุการณ์คืนค่าให้ SAP ไม่ได้ ชนิด process ส่งค่ากลับไปเปลี่ยนงานของ SAP ได้ [@sup-3353525100]
- **Substitution** เปลี่ยนค่าที่คนคีย์โดยไม่บอก และทำก่อน validation [@sup-3361878698] ส่วนแบบที่ตั้งไว้ callup point 3 ไม่ทำงานกับใบที่มาจาก MM, SD, HR หรือ BAPI [@sup-3361880555]

::: tip หาว่าจอนี้เรียก BAdI แบบ classic ตัวไหน
ตั้ง breakpoint ที่ method GET_INSTANCE ของ class CL_EXITHANDLER แล้วทำรายการหนึ่งรอบ ทุกครั้งที่หยุด ดูตัวแปร EXIT_NAME วิธีนี้ไม่เห็น BAdI รุ่นใหม่ และไม่หยุดใน update task [@sup-3353523789]
:::

## รายการเดียวที่บอกว่าอะไรเปิดอยู่

เราไม่เจอจอของ SAP ที่รวมทุกแบบไว้ที่เดียว และสถิติการรันในบทที่ 1 ก็ไม่เห็นของพวกนี้ เพราะไม่มีใครรันมันตรง ๆ คนที่ลบโปรแกรมซึ่งไม่มีใครรันมาสิบสามเดือน อาจลบ ZGGBR000 ไปด้วย แล้วบัญชีจะลงค่าขนส่งไม่ได้ทั้งบริษัท

โปรแกรม ZBCR_EXIT_LIST อ่านหกแบบมาต่อกันเป็นรายการเดียว อ่านอย่างเดียว ไม่แก้อะไร

```sapgui
id: ch13-list
caption: ผลของ ZBCR_EXIT_LIST ในบริษัทตัวอย่าง แปดบรรทัด ช่อง Active แสดงค่าตามที่ตารางเก็บ
tcode: ""
title: Company rules and code inside SAP
menu: [List, Edit, Goto, Settings, System, Help]
body:
  - table:
      cols: [{h: Kind, w: 15}, {h: Place, w: 20}, {h: Name, w: 20}, {h: Active, w: 7}]
      rows:
        - [Validation, 1000 callup 0001, ZFIHEAD, {v: "0", n: 1}]
        - {c: [Validation, 1000 callup 0002, ZFI1000, "1"], sel: true}
        - [Substitution, 1000 callup 0002, ZFITEXT, {v: "1", n: 2}]
        - ["BAdI, classic", WORKORDER_CONFIRM, ZPP_JIG_CHECK, {v: X, n: 3}]
        - {c: ["BAdI, new", INVOICE_UPDATE, ZFI_INVOICE_CHECK, X], sel: true}
        - ["BAdI, new", INVOICE_UPDATE, ZFI_INVOICE_OLD, {v: "", n: 4}]
        - [Customer exit, AIST0002, ZAA01, {v: A, n: 5}]
        - ["BTE, event", "00001030", ZFI_BTE_00001030, X]
notes:
  - "ปิดอยู่ มาจาก `T001D-ACTIV`"
  - "เปลี่ยนค่าให้เองทุกบรรทัดของ 1000 มาจาก `T001Q-ACTIV`"
  - "ของงานผลิต คู่มือ SAP PP บทที่ 18 เล่าไว้ มาจาก `SXC_ATTR-ACTIVE`"
  - "เขียนค้างไว้แล้วไม่ได้เปิด ถามก่อนลบ"
  - "สถานะของ project ใน `CMOD` มาจาก `MODATTR-STATUS` [@ds-modattr]"
```

โค้ดที่อ่านแต่ละแบบเขียนเหมือนกัน อยากเพิ่มแบบที่เจ็ดก็ทำตามนี้ ตัวอย่างคือ BAdI รุ่นใหม่

```abap code/ch13/src/zbcr_exit_list.prog.abap
  SELECT badi_name, badi_impl, active FROM badiimpl_enh
    WHERE badi_impl LIKE 'Z%' OR badi_impl LIKE 'Y%'
    ORDER BY badi_impl
    INTO TABLE @DATA(lt_new).
  LOOP AT lt_new INTO DATA(ls_new).
    APPEND VALUE #( kind = 'BAdI, new' place = ls_new-badi_name
                    name = ls_new-badi_impl active = ls_new-active ) TO gt_line.
  ENDLOOP.
```

รันในระบบจริงหลัง import ทุกครั้งแล้วเทียบกับของครั้งก่อน บรรทัดที่เพิ่ม หาย หรือเปลี่ยนสถานะโดยไม่มีใครแจ้ง คือเรื่องที่ต้องถามวันนี้ ไม่ใช่วันที่ใบแจ้งหนี้ลงไม่ได้

รายการนี้ยังไม่มี include ใน `SE95`, implicit enhancement, `VOFM`, `SHD0`, workflow และกฎของ CO ให้จดต่อท้ายด้วยมือ พร้อมคอลัมน์ที่ระบบตอบให้ไม่ได้ ได้แก่ เจ้าของกฎ เหตุผล และวันที่กฎควรหมดอายุ ถ้าคนเดิมจดช่องสุดท้ายไว้ เรื่องบ่ายนี้จะไม่เกิด

## อาการคล้ายกัน แต่คนละเหตุ

| อาการ | ดูที่ไหนก่อน | มักเป็นเพราะ |
|---|---|---|
| คีย์ค่าหนึ่ง แต่เอกสารหรือข้อความแสดงอีกค่า | `GGB4` เลือก Edit > Substituted fields [@help-c3bed953] | substitution เปลี่ยนให้ก่อนตรวจ |
| ช่องหายจากจอ หรือพิมพ์ไม่ได้ ไม่มีข้อความเลย | `SHD0` ว่ามี standard variant ไหม [@help-7df63a1c] | มีคนทำ variant แล้วตั้งเป็นมาตรฐาน |
| ติดเฉพาะงานกลางคืน คีย์เองผ่าน | ค่าที่โปรแกรมส่งเข้ามา | กฎตรวจช่องที่โปรแกรมไม่ได้ส่ง |
| ไม่ติดเลยเวลาเข้าด้วย batch input | activation level ใน `OB28` | ตั้งเป็น 2 ไว้ |
| ทุกใบของทุกคนลงไม่ได้หลัง import | ZGGBR000 ใน `SE38` สั่ง Check | `GB 306` "User exit form pool & contains a syntax error" [@ds-gb] |
| ระบบทดสอบติด ระบบจริงไม่ติด | รัน ZBCR_EXIT_LIST สองระบบแล้วเทียบ | กฎหรือ project ยังไม่ได้เปิดในระบบจริง |

::: check ก่อนปิดเรื่องของข้อความบริษัท
- รู้ class กับเลข และรู้ว่าใครสั่งให้ขึ้น ไม่ใช่แค่ทำให้หาย
- เจ้าของกฎตอบเองว่ากฎวันนี้ควรเป็นอย่างไร
- Test มีทั้งใบที่ต้องผ่านและใบที่ต้องหยุด และมีข้อที่เคยผิดก่อนแก้
- กฎข้ออื่นใน validation เดียวกันยังเปิดอยู่
- ของทุกชิ้นที่แก้มี request ของมัน และลองลงหนึ่งใบหลัง import
- จดเจ้าของ เหตุผล และวันหมดอายุไว้ในรายการจุดที่เปิดอยู่
:::
