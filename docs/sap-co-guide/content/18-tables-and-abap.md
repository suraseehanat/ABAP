# ตารางของ CO และจุดที่ ABAP เข้าไปอ่านหรือแทรกได้

จันทร์ที่ 05.04.2027 ระหว่างปิดงวด 3 บัญชีต้นทุนเดินมาหา ABAP developer พร้อมโจทย์สองข้อ ข้อแรก โปรแกรมงบประมาณของบริษัทต้องดึงรายการต้นทุนของทุก cost center ไปทุกคืน โปรแกรมเดิมเขียนไว้ตั้งแต่สมัย ECC และอ่านจาก `COEP` หลังขึ้นระบบใหม่ไม่มีใครกล้ารับรองว่ายอดครบ ข้อสอง เมื่อวันศุกร์เขาต้องรวมชั่วโมงซ่อม 411 ชั่วโมงจากไฟล์ของฝ่ายซ่อมบำรุงแล้วคีย์เข้า `KB21N` เอง และไม่อยากทำแบบนี้ทุกเดือน บทนี้ทำโจทย์ทั้งสองข้อตั้งแต่เลือกตารางจนทดสอบ แล้วตามด้วยแผนที่ตาราง จุดที่แทรกกติกาของบริษัท และเรื่องที่ทำให้ตัวเลขผิดบ่อย

ระบบของเล่มนี้คือ SAP S/4HANA Finance 1605 เรียกสั้นว่า 1605 ซึ่งใช้ SAP NetWeaver 7.50 [@sfin-admin-1605] โค้ดในบทนี้เขียนตามไวยากรณ์ของรุ่นนั้น แต่**ยังไม่เคยรันในระบบใดเลย** ให้ถือเป็นร่างที่ต้อง activate และทดสอบเองตามตารางท้ายแต่ละโจทย์ บริษัทตัวอย่างคือ ไทยแคบิเนต จำกัด เลขเอกสารและยอดเงินเป็นค่าสมมติทั้งหมด

ในเรื่องนี้ ระบบทดสอบของบริษัทตัวอย่างคัดลอกจากระบบจริงคืนวันศุกร์ที่ 02.04.2027 ยอดในบทจึงเป็นยอดหลัง `KSV5` กับ `KSU5` แต่ก่อน `KEU5` ซึ่งจะเพิ่มบรรทัดเครดิตไป CO-PA อีก

## โจทย์ที่ 1 รายการต้นทุนของ cost center แยกตามเอกสาร

ถ้าคนเดียวเปิดดูเดือนละครั้ง layout ของ `KSB1` ก็พอแล้ว (บทที่ 3) งานนี้ต้องเขียนเอง เพราะต้องส่งข้อมูลให้โปรแกรมอื่นทุกคืนโดยไม่มีคนกด แต่ใช้ `KSB1` เป็นตัวเฉลย ยอดต้องเท่ากันทุกบาท

### ขั้นที่ 1 เลือกว่าจะอ่านตารางไหน

ต้นทุนจริงของ 1605 อยู่ใน universal journal คือตาราง `ACDOCA` ตารางเดียวกับ FI (บทที่ 3) ชื่อ `COEP`, `COSP` และ `COSS` ยังอยู่ แต่กลายเป็นทางผ่าน เวลาโปรแกรมอ่านต้นทุนจริงจากชื่อเดิม ระบบพาไปที่ view ซึ่งดึงข้อมูลจาก `ACDOCA` มาให้ [@help-1fcd9254; @simpl-1511] สิ่งที่บอกว่าแถวไหนเก็บจริงที่ใดคือ **value type** (`COEP-WRTTP`) คือรหัสสองหลักที่แยกว่ายอดเป็นของจริง แผน หรือผลต่าง

| Value type | คืออะไร | เก็บจริงที่ | โปรแกรมใหม่ควรอ่านจาก |
|---|---|---|---|
| 04 | ต้นทุนจริง | `ACDOCA` | `ACDOCA` |
| 11 | ต้นทุนจริงแบบ statistical คือลงไว้ดู ไม่ใช่ผู้รับตัวจริง | `ACDOCA` ในคอลัมน์แยก และ `COEP` อีกชุดเพื่อให้โปรแกรมเก่าอ่านได้ | `ACDOCA` |
| ตัวอื่น เช่น 01 แผน 05 เป้า 31 ผลต่าง | ยอดที่ไม่ใช่ของจริง | `COEP`, `COSP_BAK`, `COSS_BAK` | ยอดรายงวดจาก `COSP`, `COSS` ทีละบรรทัดจาก `COEP` ยกเว้นแผนซึ่งอยู่ใน `COEJ` ส่วนผลต่างแยกตามสาเหตุกับ WIP ของใบสั่งผลิตอ่านจาก `COSB` |

ตารางนี้มาจากเอกสารของ S/4HANA 1511 [@simpl-1511] ซึ่งใช้โครงข้อมูลบัญชีชุดเดียวกัน เอกสารของ 1605 เองบอกสั้นกว่า คือ `COEP` ถูกแทนด้วย view เฉพาะบาง value type ส่วน `COSP` กับ `COSS` ถูกแทนด้วย view ชื่อเดียวกัน และของเดิมถูกเก็บไว้ในตารางที่ลงท้ายด้วย _BAK [@help-872f6152]

```flow
id: ch18-map
caption: ต้นทุนจริงอยู่ที่ ACDOCA โปรแกรมเก่าอ่านผ่าน view ส่วนแผน ผลต่าง commitment และงบ อยู่คนละตาราง ต่อกันด้วย OBJNR
colW: 162
gapX: 70
gapY: 34
nodes:
  - {id: csks, at: [0, 0], t: "CSKS CSKT SKAT", s: "ชื่อ cost center\nและชื่อบัญชี", k: table}
  - {id: ac, at: [1, 0], t: "ACDOCA", s: "ต้นทุนจริงทุกบรรทัด\nของ FI และ CO", k: start}
  - {id: vc, at: [2, 0], t: "V_COEP", s: "view แทน COEP\nเวลาอ่าน", k: dec}
  - {id: old, at: [3, 0], t: "โปรแกรมเดิม", s: "SELECT จาก COEP", k: ext}
  - {id: cobk, at: [1, 1], t: "COBK", s: "หัวเอกสาร CO", k: table}
  - {id: coep, at: [2, 1], t: "COEP เดิม", s: "value type ตัวอื่น", k: table}
  - {id: aufk, at: [0, 2], t: "AUFK", s: "ใบสั่งงาน ใบสั่งผลิต", k: table}
  - {id: rest, at: [1, 2], span: 3, t: "COSP COSS COSB COOI BPGE COBRB JEST", s: "แผน · ผลต่างและ WIP · commitment · งบ · ผู้รับ · สถานะ", k: warn}
edges:
  - [csks, ac, "ชื่อ"]
  - [ac, cobk, "CO_BELNR", {o: b, i: t}]
  - [old, vc, "อ่าน", {o: l, i: r}]
  - [vc, ac, "04, 11", {o: l, i: r}]
  - [vc, coep, "", {o: b, i: t}]
  - [aufk, rest, "OBJNR"]
```

โปรแกรมเดิมที่อ่าน `COEP` จึงยังรันได้ แต่ต้องไล่ดูสี่เรื่องนี้ก่อนเชื่อยอด

- **มีคำสั่งเขียนลงตารางเหล่านี้หรือไม่** view อ่านได้อย่างเดียว ต้องเปลี่ยนไปลงผ่าน BAPI คือ function ที่ SAP เปิดให้โปรแกรมอื่นเรียก [@help-3b6ad354]
- **มี database view ของบริษัทที่สร้างทับหรือไม่** Dictionary ไม่ยอมให้สร้าง view ซ้อน view ให้เปลี่ยนเป็น SELECT [@help-3b6ad354]
- **ถือว่าเลขเอกสาร CO เป็นตัวเลขหรือไม่** เลขของรายการที่มาจาก FI ตอนนี้มีตัวอักษรปน แบบเดียวกับ A00001XP00 ในบทที่ 3 [@help-a0718655]
- **กรอง value type กับ version หรือไม่** ถ้าไม่กรอง `COEP` จะปนรายการ statistical ส่วน `COSP` กับ `COSS` ต้องใส่ทั้ง `COSP-WRTTP` และ `COSP-VERSN` ไม่อย่างนั้นแผนปี 2027 จะบวกเข้ากับยอดจริง

SAP เองแนะนำให้โค้ดที่อ่าน value type 04 กับ 11 เปลี่ยนไปอ่าน `ACDOCA` ตรง และชี้ไปที่ SAP Note 2185026 [@simpl-1511] โจทย์นี้ต้องการเฉพาะต้นทุนจริง จึงเขียนใหม่ทั้งตัว

### ขั้นที่ 2 เขียนโปรแกรมอ่าน

จอเลือกรับค่าแบบเดียวกับ `KSB1` คือ controlling area ช่วง cost center และช่วงบัญชี ต่างกันที่เลือกงวดแทนวันที่ และเพิ่มสองช่องที่ `KSB1` จัดการให้เอง คือ ledger กับช่องติ๊กว่าจะรวมรายการ statistical หรือไม่

```abap
REPORT zco_cc_items.

DATA: gv_kostl TYPE csks-kostl, gv_racct TYPE acdoca-racct.

PARAMETERS: p_rldnr TYPE acdoca-rldnr DEFAULT '0L' OBLIGATORY,
            p_kokrs TYPE acdoca-kokrs OBLIGATORY,
            p_gjahr TYPE acdoca-gjahr OBLIGATORY,
            p_poper TYPE acdoca-poper OBLIGATORY.
SELECT-OPTIONS: s_kostl FOR gv_kostl OBLIGATORY, s_racct FOR gv_racct.
PARAMETERS p_stat AS CHECKBOX.

START-OF-SELECTION.
  DATA: lt_true TYPE RANGE OF acdoca-accasty, lv_cut TYPE abap_bool.
  IF p_stat = abap_false.    " KS = cost center, KL = cost center คู่กับ activity type
    lt_true = VALUE #( sign = 'I' option = 'EQ' ( low = 'KS' ) ( low = 'KL' ) ).
  ENDIF.

  SELECT a~rcntr, t~ktext, a~budat,
         CASE a~vrgng WHEN 'COIN' THEN a~belnr ELSE a~co_belnr END AS docno,
         a~vrgng, a~racct, s~txt50, a~hsl, a~rhcur, a~sgtxt, a~belnr, a~docln, a~awref, a~accasty
    FROM acdoca AS a
    LEFT OUTER JOIN csks AS c ON  c~kokrs = a~kokrs  AND c~kostl = a~rcntr
                              AND c~datab <= a~budat AND c~datbi >= a~budat
    LEFT OUTER JOIN cskt AS t ON  t~kokrs = c~kokrs  AND t~kostl = c~kostl
                              AND t~datbi = c~datbi  AND t~spras = @sy-langu
    LEFT OUTER JOIN skat AS s ON  s~ktopl = a~ktopl  AND s~saknr = a~racct
                              AND s~spras = @sy-langu
    WHERE a~rldnr = @p_rldnr AND a~kokrs = @p_kokrs
      AND a~gjahr = @p_gjahr AND a~poper = @p_poper
      AND a~rcntr IN @s_kostl AND a~racct IN @s_racct
      AND a~accasty IN @lt_true
      AND a~co_belnr <> @space
    ORDER BY a~rcntr, a~budat, a~belnr, a~docln
    INTO TABLE @DATA(lt_item).

  LOOP AT lt_item ASSIGNING FIELD-SYMBOL(<ls_item>).
    DATA(lv_row) = sy-tabix.
    AUTHORITY-CHECK OBJECT 'K_REPO_CCA'
      ID 'KOKRS' FIELD p_kokrs           ID 'KOSTL' FIELD <ls_item>-rcntr
      ID 'KSTAR' FIELD <ls_item>-racct   ID 'ACTVT' FIELD '28'.
    IF sy-subrc <> 0.
      DELETE lt_item INDEX lv_row.
      lv_cut = abap_true.
    ENDIF.
  ENDLOOP.
  IF lv_cut = abap_true.
    MESSAGE s144(kb) DISPLAY LIKE 'W'.
  ENDIF.

  TRY.
      cl_salv_table=>factory( IMPORTING r_salv_table = DATA(lo_alv)
                              CHANGING  t_table      = lt_item ).
      lo_alv->get_functions( )->set_all( ).
      lo_alv->get_columns( )->get_column( 'DOCNO' )->set_medium_text( 'Document' ).
      lo_alv->get_aggregations( )->add_aggregation( 'HSL' ).
      lo_alv->display( ).
    CATCH cx_static_check INTO DATA(lx_alv).
      MESSAGE lx_alv TYPE 'S' DISPLAY LIKE 'E'.
  ENDTRY.
```

โค้ดนี้แสดงผลเป็นตารางบนจอก่อน เพื่อให้เทียบกับ `KSB1` ได้ พอยอดตรงแล้วจึงเปลี่ยนช่วง TRY ท้ายโปรแกรมเป็นการเขียนไฟล์หรือส่งต่อ แล้วตั้งเป็นงานเบื้องหลัง ในรอบที่ส่งจริง ถ้ามีแถวถูกตัดเพราะสิทธิ์ (lv_cut) ให้หยุดและไม่ส่ง โปรแกรมงบประมาณจะได้ไม่รับยอดที่ขาด

คอลัมน์ DOCNO รวมเลขสองชุดไว้ที่เดียว รายการที่มาจาก FI ใช้เลขเอกสารบัญชี รายการที่เกิดใน CO ใช้เลข CO เพราะเป็นเลขที่คนใช้ค้น ส่วนใบเบิกของจากคลังให้ดู `ACDOCA-AWREF` คือเลขเอกสารอ้างอิง

แต่ละเงื่อนไขใส่ไว้กันยอดผิดหนึ่งแบบ ฟิลด์ของ `ACDOCA` ที่ใช้ตรวจชื่อจากเอกสารของ 1605 แล้ว [@help-182f4f55]

| ในโค้ด | ถ้าไม่ใส่จะเกิดอะไร |
|---|---|
| `ACDOCA-RLDNR` = 0L | ledger ที่ไม่ใช่ leading ledger ก็มีรายการครบชุดในตารางเดียวกัน ยอดจะคูณตามจำนวน ledger ต้นทุนจริงของ CO อิง leading ledger [@help-8a4fd753] |
| `ACDOCA-ACCASTY` เป็น KS หรือ KL | ฟิลด์นี้บอกชนิดของผู้รับตัวจริง ค่าใช้จ่ายที่ใส่ทั้งใบสั่งงานและ cost center ต้นทุนเป็นของใบ แต่ในแถวน่าจะยังมีรหัส cost center อยู่ด้วย ถ้าไม่กรอง ยอดของหน่วยงานจะสูงเกินจริง |
| `ACDOCA-CO_BELNR` ไม่ว่าง | อาจได้บรรทัดที่มี cost center ติดมา แต่ไม่ได้เป็นรายการของ CO |
| `CSKS-DATAB` กับ `CSKS-DATBI` ครอบวันที่ลงบัญชี | cost center ที่เคยเปลี่ยนชื่อหรือคนรับผิดชอบมีหลายแถว รายการเดียวจะกลายเป็นหลายบรรทัด |
| LEFT OUTER JOIN | บัญชีหรือ cost center ที่ยังไม่มีชื่อในภาษาที่ login จะหายไปทั้งบรรทัด ยอดจึงขาด |

### ขั้นที่ 3 ตรวจสิทธิ์เอง

SELECT ไม่ตรวจสิทธิ์ให้ ถ้าไม่เขียน คนที่เปิด `KSB1` ของฝ่ายอื่นไม่ได้จะเห็นเงินเดือนของทุกฝ่ายผ่านโปรแกรมนี้ โค้ดใช้ authorization object (ชุดช่องที่ระบบใช้ตรวจสิทธิ์) ชื่อ K_REPO_CCA ซึ่งคุมรายงานของ cost center ค่า 28 ในช่อง ACTVT คือแสดงรายการทีละบรรทัด [@help-4f98aa53] แถวไหนไม่มีสิทธิ์ก็ตัดออกแล้วบอกด้วย `KB 144` "Due to missing authorization, not all the data can be displayed." [@ds-kb] ต้องบอกเสมอ เพราะยอดรวมที่เหลือไม่ใช่ยอดเต็ม

บางบริษัทให้สิทธิ์ผ่าน K_CCA แทน กรณีนั้นตรวจแค่ K_REPO_CCA จะได้คำตอบผิด ให้ถามทีมที่ดูแล role ก่อนว่าบริษัทใช้ตัวไหน ความต่างของสองตัวอยู่ในหัวข้อสิทธิ์ท้ายบท

### ขั้นที่ 4 เทียบกับ KSB1

เริ่มจากสำนักงาน 1040 ผลคือสิบเจ็ดบรรทัด รวม 302,400.00 ตาม[](#fig:ch18-alv) แต่ทดสอบแค่ 1040 ไม่พอ เพราะสำนักงานไม่ได้ส่งชั่วโมงให้ใคร ให้เทียบ `KSB1` วันที่ 01.03 ถึง 31.03.2027 อย่างน้อยสาม cost center `KSB1` แสดงรายการ statistical เป็นค่าตั้งต้น ก่อนเทียบให้เลือกเหลือ value type 04 ที่ Extras > Select value types [@help-2a0fd553] และดูว่า Maximum number of hits ไม่ตัดรายการ [@help-1e0fd553]

| Cost center | ลองเพราะ | `KSB1` | ถ้าโค้ดรับแค่ KS |
|---|---|---:|---:|
| 1040 สำนักงาน | มีโอนแก้และปันส่วนออก | 302,400.00 | 302,400.00 |
| 1020 ฝ่ายซ่อมบำรุง | เครดิตชั่วโมง REPAIR 87,000.00 | −800.00 | 86,200.00 |
| 1010 ฝ่ายผลิต | เครดิตชั่วโมง LABOR กับ SETUP 1,056,000.00 | 52,800.00 | 1,108,800.00 |

ฝั่งผู้ส่งของ activity allocation ลงที่คู่ของ cost center กับ activity type ไม่ใช่ cost center เฉย ๆ ชนิดของ object จึงเป็น KL โค้ดที่รับแค่ KS จะเห็นต้นทุนที่เข้ามา แต่ไม่เห็นชั่วโมงที่ส่งออก ยอดของ 1010 จึงเกินไปกว่าหนึ่งล้านบาท ค่า KL ใน `ACDOCA-ACCASTY` เป็นข้อสรุปจากเลข object ของ CO เปิด `SE16N` ดูเอกสาร 500000207 ในระบบของคุณก่อนใช้

```sapgui
id: ch18-alv
caption: ผลของ ZCO_CC_ITEMS (ผูกกับ T-code ZCO_ITEMS) ของ cost center 1040 งวด 3/2027 สิบเจ็ดบรรทัด รวม 302,400.00 แสดงเฉพาะคอลัมน์ที่ใช้เทียบ
tcode: ZCO_ITEMS
title: "Cost Center Items by Document"
menu: [List, Edit, Goto, Views, Settings, System, Help]
body:
  - rows:
      - [{l: Cost Center, v: "1040", w: 11, ro: true, d: Office}, {l: Period, v: "003.2027", w: 9, ro: true}]
  - table:
      sel: false
      cols: [{h: Pstng Date, w: 11}, {h: Document, w: 11, n: 1}, {h: BTran, w: 6}, {h: Account, w: 8}, {h: Long text, w: 22}, {h: Amount in LC, w: 12, r: true}, {h: Text, w: 30}]
      rows:
        - [10.03.2027, "1900000510", COIN, "5400200", Office supplies, "11,300.00", Printer supplies and paper]
        - [11.03.2027, "1900000511", COIN, "5400200", Office supplies, "1,600.00", Labels and tape Bangna warehouse]
        - [16.03.2027, "1900000513", COIN, "5400500", Office consumables, "5,750.00", Pantry and meeting room supplies]
        - [18.03.2027, "200000331", {v: RKU3, n: 2}, "5400200", Office supplies, "1,600.00-", Repost line item of 1900000511]
        - [19.03.2027, "100000234", COIN, "5420100", Bank fees, "250.00", Bank fees 02/2027]
        - [22.03.2027, "1900000516", COIN, "5410100", Travel, "14,800.00", Travel ADV-7003-011]
        - [25.03.2027, "100000236", COIN, "5300200", Salaries, "306,000.00", Payroll 03/2027]
        - [31.03.2027, "100000238", COIN, "5440100", Software maintenance, "2,000.00", Recurring entry software 03/2027]
        - [31.03.2027, "300000215", COIN, "5310300", Depreciation vehicles, "25,000.00", Depreciation 03/2027]
        - [31.03.2027, "300000215", COIN, "5310400", Depreciation computers, "4,000.00", Depreciation 03/2027]
        - [31.03.2027, "300000215", COIN, "5310600", Depreciation low value, "2,500.00", Depreciation 03/2027]
        - [31.03.2027, "600000031", {v: RKIV, n: 3}, "5450100", Electricity, "4,400.00", ""]
        - [31.03.2027, "600000031", RKIV, "5400100", Cleaning, "2,000.00", ""]
        - [31.03.2027, "600000032", RKIU, "9420100", Assessment office, "56,700.00-", {v: "", n: 4}]
        - [31.03.2027, "600000032", RKIU, "9420100", Assessment office, "4,200.00-", ""]
        - [31.03.2027, "600000032", RKIU, "9420100", Assessment office, "6,300.00-", ""]
        - [31.03.2027, "600000032", RKIU, "9420100", Assessment office, "8,400.00-", ""]
        - ["", "", "", "", "", "302,400.00", {v: "", n: 5}]
notes:
  - "เลข FI ของรายการ COIN และเลข CO ของรายการที่เหลือ"
  - "โอนแก้ด้วย `KB61` เก็บที่ `ACDOCA-VRGNG`"
  - "RKIV คือ distribution RKIU คือ assessment"
  - "ผู้ส่งได้เครดิตหนึ่งบรรทัดต่อผู้รับหนึ่งราย (1010, 1020, 1030, 1050) รวม 75,600.00 ค่าใน `ACDOCA-HSL` ติดลบอยู่แล้ว ไม่ต้องกลับเครื่องหมายเอง"
  - "ต้องเท่ากับยอดรวมของ `KSB1`"
```

## โจทย์ที่ 2 ลงชั่วโมงซ่อมจากไฟล์

ฝ่ายซ่อมบำรุงส่งไฟล์สองแถวของชั่วโมงที่เหลือในเดือนมีนาคม แต่ละแถวคือผู้ส่ง activity type ผู้รับ ชั่วโมง และคำอธิบาย

```
1020;REPAIR;1010;376;Rest of March 2027
1020;REPAIR;1030;35;Rest of March 2027
```

บัญชีต้นทุนคีย์สองแถวนี้ไปแล้วเมื่อวันศุกร์ ได้เอกสาร 500000214 ยอด 82,200.00 (บทที่ 9) เราจึงรู้คำตอบล่วงหน้า โปรแกรมต้องลงได้ยอดเดียวกัน

### ขั้นที่ 1 เลือกเครื่องมือ

SAP มีโปรแกรมโอนข้อมูลจริงเข้า CO อยู่แล้วคือ `BATCHMAN` รับได้ทั้งชั่วโมง โอนต้นทุน และ statistical key figure เก็บแถวที่ไม่ผ่านไว้ให้แก้ และเตือนเมื่อโหลดไฟล์เดิมซ้ำ [@help-b56ed353; @help-b86ed353] แต่ต้องเขียน BAdI ชื่อ EXT_CO_ACTUAL_DATA มาอ่านไฟล์ก่อน ไม่อย่างนั้นไม่มีข้อมูลเข้า [@help-b56ed353] คุ้มเมื่อมีไฟล์หลายแบบ ส่วน function module รุ่นเก่าที่เลียนแบบคนคีย์จอ SAP แนะนำให้ใช้ BAPI แทน [@help-0631d553]

งานนี้มีไฟล์แบบเดียว จึงเรียก `BAPI_ACC_ACTIVITY_ALLOC_POST` ตรง วิธีเรียก BAPI โดยทั่วไปอยู่ในคู่มือ SAP MM บทที่ 24 ถ้าไฟล์เป็นการโอนต้นทุนจำนวนมากแบบ `KB11N` ใช้โครงเดียวกันได้ เปลี่ยนเป็น `BAPI_ACC_PRIMARY_COSTS_POST` กับโครงสร้างบรรทัดของมัน

### ขั้นที่ 2 วางลำดับให้ไฟล์เดียวลงได้ครั้งเดียว

ความผิดที่แพงที่สุดของโปรแกรมแบบนี้คือลงไฟล์เดิมสองครั้ง ยอดของฝ่ายผลิตจะเกินโดยไม่มี error สักข้อความ วิธีกันคือตารางของบริษัทชื่อ ZCO_HOURS_LOG หนึ่งไฟล์หนึ่งแถว key คือ MANDT กับ FILE_ID ช่องที่เหลือคือ CO_BELNR, BUDAT, ERNAM และ ERDAT ให้คนส่งไฟล์ตั้งรหัสตามกติกาเดียว เช่น REPAIR-2027-03

```flow
id: ch18-post
caption: จองรหัสไฟล์ก่อนลงเอกสาร และปล่อยสองอย่างนี้ลงฐานข้อมูลพร้อมกันด้วย commit ครั้งเดียว
colW: 166
gapX: 66
gapY: 52
nodes:
  - {id: log, at: [0, 0], t: "ดู log ของบริษัท", s: "เคยลงรหัสไฟล์นี้\nแล้วหรือยัง", k: dec}
  - {id: chk, at: [1, 0], t: "BAPI ตัว _CHECK", s: "ตรวจทุกแถว\nยังไม่ลงอะไร", k: sap}
  - {id: ins, at: [2, 0], t: "INSERT log", s: "จองรหัสไฟล์\nยังไม่ commit", k: table}
  - {id: post, at: [3, 0], t: "BAPI ตัว _POST", s: "ได้เลขเอกสาร CO\nยังไม่ commit", k: sap}
  - {id: stop, at: [0, 1], span: 2, t: "หยุด บอกเหตุผล", s: "ไม่มีเอกสารใหม่ ไม่มีแถวใน log", k: warn}
  - {id: end, at: [2, 1], span: 2, t: "COMMIT หรือ ROLLBACK ครั้งเดียว", s: "ผ่าน: เก็บทั้งเอกสารและ log\nไม่ผ่าน: หายไปทั้งคู่", k: start}
edges:
  - [log, chk, "ไม่เคย"]
  - [chk, ins, "ผ่าน"]
  - [ins, post]
  - [log, stop, "เคยแล้ว", {o: b, i: t}]
  - [chk, stop, "ไม่ผ่าน", {o: b, i: t}]
  - [post, end, "", {o: b, i: t}]
```

INSERT ทำก่อน BAPI เพราะฐานข้อมูลล็อกแถวนั้นไว้จนกว่าจะ commit [@abap-750-insert] ถ้ามีสองคนกดพร้อมกัน คนที่สองต้องรอ แล้วติด key ซ้ำก่อนได้ลงเอกสาร แถวที่ INSERT ยังถอยได้ และ BAPI ก็ไม่ commit เอง คนเรียกเป็นคนตัดสิน แต่ BAPI เขียนข้อมูลผ่าน update task [@help-4d5b102b-ecc] ซึ่งปกติทำงานแยกจากโปรแกรมหลัง commit ถ้าขั้นนั้นพัง เอกสารจะไม่เกิดแต่แถวใน log ยังอยู่ และรอบหน้าโปรแกรมจะบอกว่าไฟล์นี้ลงแล้ว โค้ดจึงสั่ง SET UPDATE TASK LOCAL ก่อน INSERT ให้ BAPI เขียนอยู่ใน database LUW เดียวกับแถวใน log [@abap-750-update-local] สองอย่างจึงอยู่หรือหายไปด้วยกัน

### ขั้นที่ 3 เขียนโปรแกรม

```abap
REPORT zco_post_hours.

PARAMETERS: p_file  TYPE string LOWER CASE OBLIGATORY,
            p_id    TYPE zco_hours_log-file_id OBLIGATORY,
            p_kokrs TYPE tka01-kokrs OBLIGATORY,
            p_budat TYPE cobk-budat OBLIGATORY,
            p_test  AS CHECKBOX DEFAULT 'X'.

DATA: gt_line TYPE STANDARD TABLE OF string,
      gt_item TYPE STANDARD TABLE OF bapiaaitm,
      gt_ret  TYPE STANDARD TABLE OF bapiret2,
      gs_log  TYPE zco_hours_log,
      gv_doc  TYPE bapidochdrp-doc_no,
      gv_bad  TYPE abap_bool,
      gs_end  TYPE bapiret2.

START-OF-SELECTION.
  " 1 ไฟล์นี้เคยลงแล้วหรือยัง
  SELECT SINGLE * FROM zco_hours_log WHERE file_id = @p_id INTO @gs_log.
  IF sy-subrc = 0.
    MESSAGE |File { p_id } is already posted as { gs_log-co_belnr }| TYPE 'S' DISPLAY LIKE 'E'.
    RETURN.
  ENDIF.

  " 2 อ่านไฟล์
  cl_gui_frontend_services=>gui_upload( EXPORTING  filename = p_file
                                        CHANGING   data_tab = gt_line
                                        EXCEPTIONS OTHERS   = 1 ).
  IF sy-subrc <> 0 OR gt_line IS INITIAL.
    MESSAGE 'File is empty or cannot be read' TYPE 'S' DISPLAY LIKE 'E'.
    RETURN.
  ENDIF.
  LOOP AT gt_line INTO DATA(gv_line).
    DATA(gv_row) = sy-tabix.
    CHECK gv_line IS NOT INITIAL.
    SPLIT gv_line AT ';' INTO DATA(gv_send) DATA(gv_type) DATA(gv_recv) DATA(gv_qty) DATA(gv_text).
    APPEND VALUE #( send_cctr = |{ gv_send ALPHA = IN WIDTH = 10 }|  acttype  = gv_type
                    rec_cctr  = |{ gv_recv ALPHA = IN WIDTH = 10 }|  seg_text = gv_text
                    activityun_iso = 'HUR' ) TO gt_item ASSIGNING FIELD-SYMBOL(<gs_item>).
    TRY.
        <gs_item>-actvty_qty = gv_qty.
      CATCH cx_sy_conversion_error.
        MESSAGE |Row { gv_row }: { gv_qty } is not a number| TYPE 'S' DISPLAY LIKE 'E'.
        RETURN.
    ENDTRY.
  ENDLOOP.

  " 3 ให้ BAPI ตรวจ ยังไม่ลงอะไร
  DATA(gs_head) = VALUE bapidochdrp( co_area = p_kokrs  docdate  = p_budat  postgdate = p_budat
                                     doc_hdr_tx = p_id  username = sy-uname ).
  CALL FUNCTION 'BAPI_ACC_ACTIVITY_ALLOC_CHECK'
    EXPORTING doc_header = gs_head
    TABLES    doc_items  = gt_item  return = gt_ret.
  PERFORM show_return.
  IF p_test = abap_true OR gv_bad = abap_true.
    WRITE: / 'Check finished, nothing posted'.
    RETURN.
  ENDIF.

  " 4 จองรหัสไฟล์ ลงเอกสาร แล้ว commit ครั้งเดียว
  SET UPDATE TASK LOCAL.    " ให้ BAPI เขียนใน database LUW เดียวกับ INSERT
  gs_log = VALUE #( file_id = p_id  budat = p_budat  ernam = sy-uname  erdat = sy-datum ).
  INSERT zco_hours_log FROM @gs_log.
  IF sy-subrc <> 0.
    MESSAGE |File { p_id } is already posted by another user| TYPE 'S' DISPLAY LIKE 'E'.
    RETURN.
  ENDIF.
  CLEAR gt_ret.
  CALL FUNCTION 'BAPI_ACC_ACTIVITY_ALLOC_POST'
    EXPORTING doc_header = gs_head
    IMPORTING doc_no     = gv_doc
    TABLES    doc_items  = gt_item  return = gt_ret.
  PERFORM show_return.
  IF gv_bad = abap_true OR gv_doc IS INITIAL.
    CALL FUNCTION 'BAPI_TRANSACTION_ROLLBACK'.
    WRITE: / 'Rolled back, nothing posted'.
    RETURN.
  ENDIF.
  gs_log-co_belnr = gv_doc.
  UPDATE zco_hours_log FROM @gs_log.
  CALL FUNCTION 'BAPI_TRANSACTION_COMMIT'
    EXPORTING wait   = abap_true
    IMPORTING return = gs_end.
  IF gs_end-type CA 'EA'.
    WRITE: / 'Update failed, check the log table and KB23N', gs_end-message(100).
  ELSE.
    WRITE: / 'Posted CO document', gv_doc.
  ENDIF.

FORM show_return.
  LOOP AT gt_ret INTO DATA(ls_ret).
    WRITE: / ls_ret-type, ls_ret-id, ls_ret-number, ls_ret-row, ls_ret-message(100).
    IF ls_ret-type CA 'EA'.
      gv_bad = abap_true.
    ENDIF.
  ENDLOOP.
ENDFORM.
```

จุดที่คนมักพลาดเมื่อเขียนโปรแกรมแบบนี้

- **ไม่มีช่องทดลองใน BAPI ตัวนี้** ตัวที่ลงจริงไม่มีพารามิเตอร์ TESTRUN ให้เรียกคู่ของมันที่ลงท้ายด้วย _CHECK แทน [@help-12afd052; @ds-bapi_acc_activity_alloc_post]
- **ศูนย์นำหน้า** BAPI รับค่าแบบที่เก็บในตาราง 1020 ต้องส่งเป็น 0000001020 คำสั่ง ALPHA = IN เติมศูนย์ให้เฉพาะค่าที่เป็นตัวเลขล้วน [@abap-750-alpha]
- **หน่วย** บนจอเห็น H แต่รหัสที่เก็บในตารางอาจเป็นตัวอื่น โค้ดจึงส่งรหัส ISO ของชั่วโมงคือ HUR ทางช่อง ACTIVITYUN_ISO [@ds-bapiaaitm]
- **ราคา** ไม่ส่ง เหมือนที่ไม่มีใครพิมพ์ราคาใน `KB21N` ระบบควรหาราคาแผน 200.00 ให้เอง ดูจากยอดหลังลง
- **คำเตือน** ช่อง IGNORE_WARNINGS เว้นว่างไว้ โค้ดจึงถือว่าไม่ได้เลขเอกสารคือไม่สำเร็จ แม้ไม่มี error
- **งานเบื้องหลัง** GUI_UPLOAD อ่านไฟล์จากเครื่องของคนกด จึงใช้ในงานเบื้องหลังไม่ได้ ถ้าจะตั้งเวลา ต้องวางไฟล์บน application server แล้วอ่านด้วย OPEN DATASET
- **ไฟล์ใหญ่** หนึ่งไฟล์คือหนึ่งเอกสาร เลขบรรทัด `COEP-BUZEI` มีแค่สามหลัก และหนึ่งแถวในไฟล์ได้อย่างน้อยสองบรรทัด ไฟล์หลายร้อยแถวจึงน่าจะต้องแบ่งเป็นหลายเอกสาร

### ขั้นที่ 4 ทดสอบให้ครบทุกทาง

ในระบบทดสอบ กลับรายการ 500000214 ด้วย `KB24N` ก่อน ยอดของ 1020 จะเปลี่ยนจาก −800.00 เป็น 81,400.00 ไฟล์ที่ถูกต้องต้องได้เอกสารเดียวใต้บัญชี 9430200 Maintenance hours เดบิต 1010 ยอด 75,200.00 (376 ชั่วโมง) กับ 1030 ยอด 7,000.00 (35 ชั่วโมง) เครดิต 1020 ยอด 82,200.00 (411 ชั่วโมง)

เรื่องงวดที่ล็อกต้องลองจริง เพราะมีสองชั้น `OKP1` ล็อกแยกตามรายการธุรกิจของ CO [@help-00fed653] ชั่วโมงซ่อมคือ RKL [@help-3fbbd653] และงวดของ FI ก็ถูกตรวจด้วย [@help-276e8854] ในระบบจริงบัญชีต้นทุนล็อกแถว RKL ของงวด 3 ในวันนี้ (บทที่ 17) ไฟล์ที่มาช้าจึงต้องไม่ผ่าน โปรแกรมไม่ควรเปลี่ยนวันที่ลงบัญชีให้เอง ให้หยุดแล้วให้บัญชีต้นทุนตัดสินว่าจะขอเปิดงวดหรือลงงวดถัดไป เรายังยืนยันไม่ได้ว่าข้อความของงวดที่ล็อกใน CO คือเลขใด ให้จดจากการลองครั้งนี้

ในตาราง RETURN ที่ BAPI ส่งกลับ ชนิด E กับ A คือไม่ผ่าน W คือคำเตือน S คือสำเร็จ และช่อง ROW ชี้กลับไปหาแถวในไฟล์ (นับเฉพาะแถวที่มีข้อมูล) ไล่ลองตามนี้

| ลอง | ต้องเห็น |
|---|---|
| แถวที่สองพิมพ์ผู้รับเป็น 1O30 (ตัวอักษร O แทนเลขศูนย์) | แถวชนิด E ที่ ROW 2 น่าจะเป็น `KI 265` แถวแรกที่ถูกก็ต้องไม่ลง |
| แถวที่สองพิมพ์ชั่วโมงเป็น 35 H | หยุดก่อนเรียก BAPI ข้อความ Row 2: 35 H is not a number |
| ไฟล์ที่ถูก ติ๊ก Test run | ไม่มี E หรือ A ขึ้นว่า Check finished, nothing posted และยอดของ 1020 ยังเป็น 81,400.00 |
| ไฟล์ที่ถูก เอาติ๊กออก | ได้เลขเอกสาร CO หนึ่งเลข ยอดของ 1020 กลับมาเป็น −800.00 |
| รันไฟล์เดิมซ้ำ | หยุดตั้งแต่ต้น บอกเลขเอกสารเดิม ยอดไม่ขยับ |
| ล็อกรายการ RKL งวด 3 ที่ `OKP1` แล้วรันไฟล์รหัสใหม่ | ไม่ผ่าน ไม่มีเอกสาร และไม่มีแถวใหม่ใน log จดไว้ว่าติดที่ _CHECK หรือ _POST |
| ผู้ใช้ที่ไม่มีสิทธิ์ลงชั่วโมง | ไม่ผ่าน และรู้ว่าขาดสิทธิ์อะไร |

เครื่องหมาย & ในข้อความคือที่ที่ระบบใส่ค่าจริง ข้อความที่อาจอยู่ในตาราง RETURN มีตามนี้ คำแปลมาจากความหมายของข้อความ SAP ไม่ได้บอกว่าขึ้นเมื่อไร [@ds-ki; @ds-kl; @ds-bk; @ds-f5]

| ข้อความ | แปลว่า | ทำอย่างไร |
|---|---|---|
| `KI 265` Cost center &/& does not exist | รหัสผิด หรือลืมเติมศูนย์นำหน้า | แก้ไฟล์ ถ้าทุกแถวขึ้นแบบนี้ให้ดูโค้ดที่เติมศูนย์ |
| `KL 023` No control record for & in version & / & activity planning/qty planning | ไม่มีแผนของคู่ cost center กับ activity type ในปีนั้น | แก้ไฟล์ หรือให้บัญชีต้นทุนลงแผนที่ `KP26` |
| `BK 057` No activity prices exist for &/& | มีคู่แต่ไม่มีราคา | ให้บัญชีต้นทุนลงราคาก่อน |
| `KI 592` No authorization to enter & in CO area & | ผู้ใช้ไม่มีสิทธิ์ลงรายการธุรกิจนี้ | เพิ่ม K_VRGNG ของ RKL ใน role ของผู้ใช้หรือของงานเบื้องหลัง |
| `F5 201` Posting period & & is not open | งวดปิดใน FI | ถามหัวหน้าบัญชี อย่าเลื่อนวันที่เอง |

ถ้าลงไปแล้วเจอว่าไฟล์ผิด กลับรายการทั้งใบด้วย `KB24N` หรือ `BAPI_ACC_ACT_POSTINGS_REVERSE` แล้วให้คนส่งไฟล์แก้และตั้งรหัสใหม่ เช่น REPAIR-2027-03B อย่าลบแถวเดิมใน log เพราะแถวนั้นเป็นหลักฐานว่าเคยลงอะไรไป

## แผนที่ตารางของ CO

ตารางกลุ่มนี้ใช้บ่อยตอนทำรายงาน ช่องสุดท้ายที่ไม่มีเลขอ้างอิงแปลว่าเราไม่พบชื่อนั้นในรายการตารางที่ถูกแทน จึงน่าจะยังเป็นตารางปกติ เปิด `SE11` ดูในระบบของคุณก่อนใช้

| ตาราง | เก็บอะไร | ต่อหรือค้นด้วย | บน 1605 |
|---|---|---|---|
| `ACDOCA` | ทุกบรรทัดของ FI และ CO | RLDNR, RBUKRS, GJAHR, BELNR, DOCLN | ตารางหลักของยอดจริง [@help-182f4f55] |
| `COBK` | หัวเอกสาร CO คำอธิบาย เลขอ้างอิง `COBK-STOKZ` บอกว่าถูกกลับรายการแล้ว | KOKRS, BELNR ตรงกับ `ACDOCA-CO_BELNR` | ยังเขียนเหมือนเดิม [@simpl-1511] |
| `COEP` | รายการของ CO ทีละบรรทัด | OBJNR, GJAHR, WRTTP, VERSN | 04 กับ 11 มาทาง view ตัวอื่นอยู่ที่เดิม [@simpl-1511] |
| `COSP` `COSS` | ยอดรายงวด จากภายนอก และจากการย้ายภายใน CO | OBJNR, GJAHR, WRTTP, VERSN, KSTAR | เป็น view แผนอยู่ใน `COSP_BAK` `COSS_BAK` [@help-872f6152; @simpl-1511] |
| `COEPL` `COSL` `COST` | ชั่วโมงรายบรรทัด ชั่วโมงรายงวด และราคา ส่วน statistical key figure อยู่ที่ `COEPR` กับ `COSR` | OBJNR ของคู่ cost center กับ activity type | สองตัวแรกยังถูกเขียนตอนลงชั่วโมง [@help-12afd052] |
| `COSB` `COOI` | ผลต่างและ WIP ของใบสั่งผลิต · commitment | OBJNR | ยังใช้ [@simpl-1709] |
| `CSKS` `CSKT` | cost center และชื่อ | KOKRS, KOSTL, DATBI | ยังใช้ [@help-5c42de53] |
| `SKA1` `SKAT` `CSKB` | บัญชี ชื่อบัญชี และ cost element category | KTOPL, SAKNR · KOKRS, KSTAR | cost element ดูแลเป็นบัญชี G/L [@help-276e8854] |
| `AUFK` | ใบสั่งงานและใบสั่งผลิต | AUFNR, OBJNR | ยังใช้ [@help-1c42de53] |
| `COBRB` `JEST` | ผู้รับใน settlement rule และสถานะของใบ | OBJNR | `JEST` ยังใช้ [@help-1c42de53] |
| `SETHEADER` `SETNODE` `SETLEAF` | กลุ่ม กลุ่มย่อย และค่าในกลุ่ม | SETCLASS, SUBCLASS, SETNAME | |
| CE11000 ถึง CE41000 | CO-PA แบบ costing-based ของ operating concern 1000: รายการจริง แผน ยอดรวม และ segment [@help-975cd353] | PAOBJNR | ยังแยกจาก universal journal [@help-1fcd9254] |

ตารางของงบอยู่ท้ายบทที่ 7 และน่าจะยังแยกจาก `ACDOCA` ตารางของใบคำนวณต้นทุนอยู่ท้ายบทที่ 10 ของ cycle อยู่ท้ายบทที่ 8 และของการล็อกงวดอยู่ท้ายบทที่ 17

**OBJNR** คือเลข object ที่ทำให้ cost center ใบสั่งงาน และ WBS element ใช้ตารางยอดร่วมกันได้ [@help-0705d652] สองตัวแรกบอกชนิด เช่น KS cost center และ OR ใบสั่งงาน ใบสั่งงานภายในกับใบสั่งผลิตใช้ชนิดเดียวกันเพราะอยู่ตารางเดียวกัน [@ds-j_obart] อย่าต่อเลขนี้เอง ให้ join กับ `AUFK-OBJNR` หรือ `CSKS-OBJNR` แล้วอ่านรหัสจริงจากตารางนั้น ถ้ามีแต่เลข object ใช้ function module `OBJECT_KEY_GET_KS`, `OBJECT_KEY_GET_OR` หรือ `OBJECT_KEY_GET_KL` แปลงกลับ บนจอ คนใช้เห็นชนิดเป็น CTR กับ ORD ไม่ใช่ KS กับ OR

## จุดที่แทรกกติกาของบริษัท

เริ่มจากค่าตั้งก่อน แล้วค่อย BAdI แล้วค่อย customer exit (คำอธิบายแต่ละแบบอยู่ในคู่มือ SAP SD เชื่อมโมดูล บทที่ 11) CO มีเครื่องมือที่ไม่ต้องเขียนโค้ดสองตัว คือ **validation** ตรวจแล้วขึ้นข้อความ กับ **substitution** เปลี่ยนค่าให้เอง

### ตัวอย่าง: 1090 รับได้แค่สองบัญชี

Cycle DIST01 เอาออกจาก 1090 เฉพาะค่าไฟ 5450100 กับค่าทำความสะอาด 5400100 (บทที่ 8) ถ้าใครลงค่าโทรศัพท์ที่ 1090 ยอดจะค้างอยู่ตรงนั้นทุกสิ้นเดือน และจะรู้ก็ตอนกระทบยอด บัญชีต้นทุนจึงขอให้ระบบไม่รับตั้งแต่ตอนลง ทำเป็น validation ได้โดยไม่ต้องเขียนโค้ด

1. สร้างข้อความของบริษัทใน `SE91` เช่น class ZCO เลข 010 "Cost center & cannot take account &" ต้องอยู่ใน development class ที่ transport ได้ ไม่อย่างนั้นข้อความจะไม่ตามไปกับ validation [@help-45bed953]
2. เปิด `GGB0` เลือก application area CO กับ callup point 0001 (จุดที่โปรแกรมของ SAP แวะมาตรวจกฎ) แล้วเลือก Validation > Create ตั้งชื่อ ZCO1090 (ยาวได้เจ็ดตัว) แล้วเพิ่ม step [@help-d473c253]
3. ใส่ prerequisite คือเมื่อไรจึงตรวจ check คือต้องเป็นอย่างไรจึงผ่าน และข้อความ ตาม[](#fig:ch18-ggb0)
4. เปิด `OKC7` กด New entries ใส่ controlling area 1000, callup point 0001, ชื่อ validation และ activation level 1 [@ds-img-okc7]

Callup point 0001 ของ CO ทำงานกับทุกรายการที่เกี่ยวกับ CO จาก FI และทุกรายการที่ลงใน CO เอง [@ds-img-okc7] กฎเดียวจึงกันได้ทั้งใบแจ้งหนี้และการโอนแก้ แต่ก็แปลว่ากฎที่เขียนพลาดหยุดได้ทั้งบริษัท ก่อนเปิดใช้ให้ลอง Validation > Simulate ใส่ค่าเอง [@help-c0bed953] แล้วลงรายการจริงในระบบทดสอบ ตอนย้ายขึ้นระบบจริง validation มีฟังก์ชัน transport ของตัวเอง อยู่ใน IMG ส่วน General Controlling [@ds-img-okc7]

```sapgui
id: ch18-ggb0
caption: GGB0 ขั้นเดียวของ validation ZCO1090 อ่านว่า ถ้าเป็น 1090 บัญชีต้องเป็น 5400100 หรือ 5450100
tcode: GGB0
title: "Create Validation: ZCO1090 - Step 001 - Overview"
menu: [Validation, Edit, Goto, Extras, Environment, System, Help]
body:
  - group: Prerequisite
    n: 1
    text: "COBL-KOKRS = '1000' AND COBL-KOSTL = '0000001090'"
  - group: Check
    n: 2
    text: "COBL-HKONT = '0005400100' OR COBL-HKONT = '0005450100'"
  - group: Message
    rows:
      - [{l: Message type, v: E, w: 3}, {l: Message number, v: "010", w: 4, d: ZCO}]
      - [{l: Output fields 1, v: COBL-KOSTL, w: 14, n: 3}, {l: Output fields 2, v: COBL-HKONT, w: 14}]
notes:
  - "ถ้าไม่จริง ระบบปล่อยผ่านโดยไม่ตรวจ ต้องใส่ศูนย์นำหน้าให้ครบสิบหลัก"
  - "ถ้าไม่จริง ระบบขึ้นข้อความ บัญชีที่อนุญาตเพิ่มที่นี่"
  - "ค่าที่จะไปแทน & ตัวแรกและตัวที่สองในข้อความ"
```

| ลอง | ต้องเห็น |
|---|---|
| `FB60` บัญชี 5440200 เข้า 1090 | ข้อความ 010 ลงไม่ได้ |
| `FB60` บัญชี 5450100 เข้า 1090 | ผ่าน |
| `FB60` บัญชี 5440200 เข้า 1040 | ผ่าน เพราะไม่เข้า prerequisite |
| `KB61` โอนรายการของแถวก่อนหน้าจาก 1040 ไป 1090 | ข้อความ 010 |
| `KSV5` ทั้ง cycle DIST01 | ผ่าน และ 1090 ถูกเครดิตครบ 64,000.00 |

ถ้าผลไม่ตรง เปิด Extras > Switch on trace แล้วลงรายการจากอีก session ระบบจะแสดงค่าที่ใช้ตรวจ มีผลเฉพาะผู้ใช้ที่เปิด [@help-bdbed953] แถว `KB61` ควรเปิดดูทุกครั้ง เพราะเราไม่พบเอกสารที่บอกว่ารายการที่เกิดใน CO เติมเลขบัญชีไว้ที่ช่อง HKONT ของ COBL เรื่องที่พลาดบ่อยคือลำดับของ AND กับ OR ระบบทำ NOT ก่อน ที่เหลือทำเรียงจากซ้ายไปขวา ไม่ได้ทำ AND ก่อนแบบใน ABAP [@help-9cbed953] ถ้าใช้ปนกันให้ใส่วงเล็บ

ตอนตั้งค่าอาจเจอ `GB 085` "Syntax error in the validation check" ให้ดูเครื่องหมายคำพูดเดี่ยวกับช่องว่างรอบเครื่องหมายเท่ากับ ส่วน `KT 371` "Enter validation name or reset degree of activation" แปลว่าเปิดใช้แต่ลืมใส่ชื่อ [@ds-gb; @ds-kt]

Substitution สร้างที่ `GGB1` เปิดใช้ที่ `OKC9` มี callup point 0001 เหมือนกัน แต่เอกสารบอกว่าใช้กับรายการจาก FI และรายการที่ลงด้วยมือใน CO เท่านั้น [@ds-img-okc9] อย่าคาดว่าจะเปลี่ยนผู้รับของ `KSV5` ได้ ถ้าแค่อยากให้บัญชีหนึ่งมีผู้รับตั้งต้น ใช้ `OKB9` (บทที่ 4) ไม่ต้องทำ substitution

### จุดอื่นที่แทรกได้

| งาน | ใช้ | ชื่อที่ต้องรู้ |
|---|---|---|
| ฟิลด์ของบริษัทในบรรทัดบัญชี | Coding block | ค่าลงไปถึง journal entry ด้วย [@help-1fcd9254] |
| คอลัมน์เพิ่มหรือสิทธิ์เพิ่มใน `KSB1` | Customer exit COOMEP01 | `EXIT_SAPLKAEP_001` คอลัมน์ `EXIT_SAPLKAEP_005` สิทธิ์ [@ds-img-coomep01] |
| ฟิลด์เพิ่มในทะเบียน cost center | Customer exit COOMKS01 | `EXIT_SAPLKMA1_001` และ `EXIT_SAPLKMA1_002` [@help-ab0ad553] |
| ตรวจใบสั่งงานตามกติกาของบริษัท | Customer exit COOPA_01 | `EXIT_SAPLRKIO_001` ทะเบียน `EXIT_SAPLRKIO_002` ตอนทำรายการ [@ds-img-coopa01; @help-1c42de53] |
| คุมว่าใครแก้และใครรัน cycle ไหน | Customer exit SAPMKAL1 และ SAPMKGA2 | `EXIT_SAPMKAL1_001` และ `EXIT_SAPMKGA2_001` [@ds-img-cycle] |
| ให้ราคาต่อชั่วโมงใน `KB21N` มาจากที่อื่น | BAdI EXT_VALUATION_IAA | method GET [@ds-img-extval] |
| จำกัดผู้รับที่โอนแก้ด้วย `KB61` | BAdI KB6X_CUST_CHECK | method CHECK_AUTHORITY ได้ผู้รับเดิมและใหม่ [@ds-if_ex_kb6x_cust_check] |
| ตรวจ account assignment ด้วยโค้ด | BAdI CHECK_COBL_ADDON | method CHECK ได้โครงสร้าง COBL [@ds-if_ex_check_cobl_addon] |

BAdI สองตัวท้ายรู้หน้าที่จากชื่อ interface เท่านั้น เปิด `SE18` อ่านเอกสารก่อนใช้ customer exit ต้องใส่ใน project ของ `CMOD` และ activate จึงมีผล และห้ามมี COMMIT WORK, ROLLBACK หรือคำสั่งแก้ตารางของ SAP ข้างใน [@ds-img-coopa01]

## สิทธิ์ที่โปรแกรมต้องรู้จัก

| Object | คุมอะไร | ฟิลด์ |
|---|---|---|
| K_REPO_CCA | รายงานของ cost center 27 ยอดรวม 28 รายการ 29 ข้อมูลที่เก็บไว้ | KOKRS, KOSTL, KSTAR, ACTVT |
| K_CCA | ทะเบียน แผน และรายงานของ cost center ตามพื้นที่รับผิดชอบ การดูรายการคือ action 3028 [@help-c351d753] | RESPAREA, CO_ACTION, KSTAR |
| K_ORDER | ทะเบียน แผน งบ และรายงานของใบสั่งงาน เช่น action 0011 release และ 1502 แก้งบ [@help-c651d753] | RESPAREA, AUFART, AUTHPHASE, CO_ACTION, KSTAR |
| K_VRGNG | ลงรายการจริงและรันปันส่วน แยกตามรายการธุรกิจ | KOKRS, CO_VRGNG, ACTVT |

ชื่อและฟิลด์มาจากหน้าความปลอดภัยของ 1605 [@help-4f98aa53] พื้นที่รับผิดชอบ (RESPAREA) คือ cost center หรือกลุ่มในลำดับชั้นมาตรฐาน ถ้าให้สิทธิ์ที่กลุ่ม สิทธิ์ลงไปถึงทุกตัวข้างใต้ แต่ใช้กับการปันส่วนแผนและการลงรายการจริงไม่ได้ [@help-c30e0252] คนที่ดู cost center ของตัวเองได้จึงไม่ได้แปลว่าลง `KB21N` ได้ ถ้าโปรแกรมติดสิทธิ์โดยไม่รู้ว่าขาดอะไร ให้ผู้ใช้คนนั้นเปิด `SU53` ทันทีหลังเจอ error

## กับดักที่ทำให้ตัวเลขผิดโดยไม่มี error

- **เครื่องหมาย** ยอดใน `ACDOCA` และ `COEP` ติดลบมาแล้วเมื่อเป็นเครดิต แต่ `BSEG-DMBTR` เป็นบวกเสมอและต้องดู `BSEG-SHKZG` โค้ดที่ย้ายมาจากรายงาน FI มักกลับเครื่องหมายซ้ำ
- **สกุลเงิน** `ACDOCA-HSL` คือสกุลเงินของบริษัท `ACDOCA-KSL` คือสกุลเงินที่สอง ซึ่งมาจากสกุลเงินของ controlling area [@simpl-1511] บริษัทตัวอย่างใช้บาททั้งคู่จึงไม่เห็นความต่าง ถ้า controlling area เป็นดอลลาร์ ให้ถามคนใช้ก่อนว่าต้องการเทียบกับคอลัมน์ไหนของ `KSB1`
- **ศูนย์นำหน้า** cost center กับบัญชีสิบหลัก ใบสั่งงานสิบสองหลัก ถ้า SELECT ด้วย 800012 แทน 000000800012 โปรแกรมจะบอกว่าใบนี้ไม่มีต้นทุน
- **งวดพิเศษ** รายการของงวด 13 ถึง 16 ลงวันที่ในเดือนธันวาคมเหมือนงวด 12 โปรแกรมที่เลือกด้วยงวดกับ `KSB1` ที่เลือกด้วยวันที่จะต่างกันในเดือนธันวาคม
- **กลุ่มของ cost center** `SETLEAF` มีเฉพาะค่าที่ใส่ในกลุ่มนั้นโดยตรง กลุ่มย่อยอยู่ใน `SETNODE` อ่านแค่ตารางแรกจะได้สมาชิกไม่ครบ ให้หา set ID ด้วย `G_SET_GET_ID_FROM_NAME` (set class 0101 คือกลุ่ม cost center [@ds-setclass]) แล้วให้ `G_SET_GET_ALL_VALUES` ไล่ทุกชั้นมาให้ กลุ่ม OFFICE-RCV ต้องได้ 1010, 1020, 1030 และ 1050 ถ้าได้ตารางว่าง ให้หยุดก่อน SELECT เพราะเงื่อนไขที่ว่างแปลว่าเอาทุก cost center

## BAPI ที่ใช้กับงาน CO

| งานเดียวกับ | BAPI | ทดลองก่อนด้วย |
|---|---|---|
| `KS01` | `BAPI_COSTCENTER_CREATEMULTIPLE` | พารามิเตอร์ TESTRUN |
| `KO01` | `BAPI_INTERNALORDER_CREATE` | TESTRUN ทดลองผ่านได้ `KO 497` "Creating an order was simulated without errors" [@help-1c42de53] |
| `KB11N` | `BAPI_ACC_PRIMARY_COSTS_POST` | `BAPI_ACC_PRIMARY_COSTS_CHECK` [@help-8c0dec51] |
| `KB21N` | `BAPI_ACC_ACTIVITY_ALLOC_POST` | `BAPI_ACC_ACTIVITY_ALLOC_CHECK` |
| `KB31N` | `BAPI_ACC_STAT_KEY_FIG_POST` | `BAPI_ACC_STAT_KEY_FIG_CHECK` |
| `KB24N` | `BAPI_ACC_ACT_POSTINGS_REVERSE` | ไม่มี |
| `KP06` | `BAPI_COSTACTPLN_POSTPRIMCOST` | `BAPI_COSTACTPLN_CHECKPRIMCOST` |
| `KP26` | `BAPI_COSTACTPLN_POSTACTOUTPUT` | `BAPI_COSTACTPLN_CHECKACTOUTPUT` |

ตัวกลับรายการใช้กับเอกสารที่ลงด้วยมือใน CO ได้ทุกแบบ รวมถึงของ `KB11N` เราไม่พบ BAPI สำหรับแก้ใบสั่งงานที่สร้างแล้ว ส่วนรอบปันส่วนกับปิดยอดให้ตั้งเป็นงานเบื้องหลังจากจอเดิม (บทที่ 17)

::: s4 S/4HANA รุ่นเต็ม
SAP ประกาศสถานะของตารางและ API สำหรับ S/4HANA private cloud ไว้ โดย `ACDOCA` อยู่ในกลุ่มที่จะไม่เปิดให้โค้ดของลูกค้าใช้ตรง ให้ใช้ CDS view เช่น I_JournalEntryItem แทน [@rel-acdoca] และตั้งแต่ 1610 มีตาราง `ACDOCP` สำหรับแผนเพิ่มมา [@simpl-2023] ซึ่ง 1605 ยังไม่มี
:::

::: check ก่อนส่งโปรแกรมให้บัญชีต้นทุน
- รายงาน: ใส่ ledger กรองทั้ง KS และ KL และเทียบกับ `KSB1` ของหน่วยงานที่ส่งชั่วโมงแล้ว
- รายงาน: ตรวจสิทธิ์ทุกแถว และบอกผู้ใช้เมื่อมีแถวถูกตัด
- โปรแกรมลงรายการ: รันไฟล์เดิมซ้ำแล้วไม่ได้เอกสารใหม่ และลองกับงวดที่ล็อกแล้ว
- ไม่มีคำสั่ง INSERT, UPDATE หรือ DELETE กับตารางของ SAP แม้แต่บรรทัดเดียว
:::
