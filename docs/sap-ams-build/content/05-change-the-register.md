# ฟังก์ชันย้ายห้องและลงวันที่นับ

วันอังคารที่ 2 กุมภาพันธ์ 2027 บัญชีลองรันค่าเสื่อมงวด 01/2027 ในระบบทดสอบ ได้ 318,500 บาท ทั้งที่ควรได้ 333,500 ยอดที่ขาด 15,000 เท่ากับค่าเสื่อมหนึ่งเดือนของรถยก 310005-0 พอดี พอเปิด `AS03` ดูรถคันนี้ ก็เห็นช่อง Asset shutdown ถูกติ๊กไว้ตั้งแต่ 01.01.2027 แต่ถามทั้งทีมบัญชีแล้วไม่มีใครติ๊ก

คนติ๊กคือโปรแกรม นักพัฒนาคนหนึ่งใช้แอปตัวทดลองส่งที่ตั้งเข้า SAP โดยใส่วันเริ่มเป็นวันแรกของปี ตอนนั้นรถยกมีสถานะ ส่งซ่อม ใน AMS เขาเห็นช่อง SHUTDOWN อยู่ในกลุ่มข้อมูลเดียวกับที่ตั้ง เลยส่งไปด้วย SAP ตอบว่าแก้แล้ว ไม่มี error

ช่องนี้มีไว้หยุดค่าเสื่อมโดยเฉพาะ คู่มือ Asset Accounting บทที่ 6 จึงห้ามผูกสถานะ ส่งซ่อม กับช่องนี้

```sapgui
id: b05-shutdown
caption: ทะเบียนรถยกในระบบทดสอบ หลังแอปตัวทดลองส่งที่ตั้งพร้อมสถานะ ส่งซ่อม
tcode: AS03
title: "Display Asset: Master data"
menu: [Asset, Edit, Goto, Extras, Environment, Settings, System, Help]
apptb: [Asset values]
head:
  - rows:
      - [{l: Asset, v: "310005", w: 13, ro: true}, {v: "0", w: 5, ro: true}, {t: Forklift 2.5 T}]
      - [{l: Class, v: "3100", w: 8, ro: true, d: Vehicles}, {l: Company Code, v: "1000", w: 5, ro: true}]
tabs: [General, Time-dependent, Allocations, Origin, Net Worth Tax, Deprec. Areas]
active: 1
body:
  - group: Interval from 01.01.2027 to 31.12.9999
    rows:
      - [{l: Cost Center, v: "1010", w: 11, ro: true, d: Production}]
      - [{l: Plant, v: "1000", w: 5, ro: true, d: Rayong Plant}]
      - [{l: Location, v: PRESS, w: 11, ro: true, d: Press shop, n: 1}]
      - [{l: Room, v: "", w: 9, ro: true}]
      - [{cb: true, l: Asset shutdown, ro: true, n: 2}]
notes:
  - "ช่องเดียวที่ตั้งใจส่ง ตำแหน่งช่องบนจอของคุณอาจต่างไป"
  - "ช่วงที่ติ๊กไว้ SAP ไม่คิดค่าเสื่อม ถ้า depreciation key ยอมให้หยุด และอายุใช้งานยืดออกเท่าช่วงที่หยุด [@help-6d3dde53] เก็บที่ `ANLZ-XSTIL`"
```

บทนี้เขียน class ที่ยอมให้ AMS แก้ทะเบียนได้แค่เจ็ดช่อง แล้วใช้มันย้ายเครื่องเชื่อมจุดเข้าห้อง W-02 กับลงวันที่นับ การแก้หนึ่งครั้งที่ AMS ส่งมา เล่มนี้เรียกว่า **รายการ** ส่วนการเปิดให้ AMS เรียก และการกันไม่ให้รายการเดียวลงซ้ำ อยู่บทที่ 9

ลำดับในรูปนี้มาจากคู่มือ Asset Accounting บทที่ 22 เลข 1 ถึง 6 ตรงกับเลขในโค้ดของขั้นที่ 2

```flow
id: b05-steps
caption: การย้ายหนึ่งครั้งในฟังก์ชันเดียว ไม่ผ่านตรงไหนก็หยุดตรงนั้น
colW: 184
gapX: 40
gapY: 44
nodes:
  - {id: msg, at: [0, 0], t: "รายการจาก AMS", s: "ย้ายไป WELD / W-02", k: ext}
  - {id: seven, at: [1, 0], t: "ชื่อช่อง", s: "นอกเจ็ดช่องไม่รับ", k: proc}
  - {id: s1, at: [2, 0], t: "1 อ่าน", s: "SAP มีค่าอะไรอยู่", k: sap}
  - {id: s2, at: [3, 0], t: "2 เทียบ", s: "ตรงแล้วไม่ต้องเขียน", k: proc}
  - {id: s3, at: [3, 1], t: "3 ตรวจ", s: "ที่ตั้ง และช่วงที่ใหม่กว่า", k: proc}
  - {id: s4, at: [2, 1], t: "4 เรียก BAPI", s: "ถ้าแค่ลอง จบตรงนี้", k: sap}
  - {id: s5, at: [1, 1], t: "5 Commit", s: "รอจน SAP เขียนเสร็จ", k: sap}
  - {id: s6, at: [0, 1], t: "6 อ่านกลับ", s: "ค่าตรงจึงตอบว่าเสร็จ", k: sap}
edges:
  - [msg, seven]
  - [seven, s1]
  - [s1, s2]
  - [s2, s3]
  - [s3, s4]
  - [s4, s5]
  - [s5, s6]
```

## ก่อนเริ่มต้องมีอะไรพร้อม

| ต้องมี | ใครเตรียม | ถ้าขาด |
|---|---|---|
| ข้อตกลงว่า AMS แก้ได้เจ็ดช่องไหน (คู่มือ Asset Accounting บทที่ 20 และ 22) | บัญชีสินทรัพย์กับหัวหน้าโครงการ | วันที่มีคนขอช่องที่แปด จะไม่มีใครตอบได้ว่าทำได้ไหม |
| Package ZAMS กับ transport request (บทที่ 2) | คุณเอง | โค้ดค้างอยู่ในระบบพัฒนา |
| SAP จำลองที่สร้างแล้ว (บทที่ 2) | คุณเอง | ลองขั้นที่ 1 ถึง 5 ไม่ได้ |
| ทะเบียนทดสอบ asset class ละหนึ่งใบ อย่างน้อยหนึ่งใบยังไม่เคยย้าย และสิทธิ์แก้ทุกใบ | บัญชีสินทรัพย์ กับทีมสิทธิ์ของ SAP | หยุดที่ขั้นที่ 6 |

ขั้นที่ 1 ถึง 5 ลองกับ SAP จำลอง ซึ่งรันโค้ดของบทนี้อยู่แล้ว ใน SAP ของคุณค่อยสร้างรวดเดียวในขั้นที่ 6

## ขั้นที่ 1 ให้ผ่านแค่เจ็ดช่อง

`BAPI_FIXEDASSET_CHANGE` คือฟังก์ชันที่ SAP เปิดให้โปรแกรมอื่นใช้แก้ทะเบียน คู่มือของ SAP ยกตัวอย่างการแก้ที่ตั้งกับวันที่ตรวจนับไว้เอง [@help-8f40de53] แต่มันรับได้มากกว่านั้นมาก คือข้อมูล 11 กลุ่ม แล้วยังมีตารางค่าเสื่อมอีก [@ds-bapi-change] เฉพาะ TIMEDEPENDENTDATA ซึ่งเป็นกลุ่มที่มีที่ตั้ง ก็มี 32 ช่อง [@ds-feglg003] ช่องที่ไม่กระทบเงินกับช่องที่กระทบอยู่ปนกัน

| ลำดับที่ | ช่อง | แก้แล้วเกิดอะไร | AMS |
|---:|---|---|---|
| 4 | COSTCENTER | หน่วยงานที่รับค่าเสื่อมเปลี่ยน บางบริษัทระบบลงเอกสารโอนให้ด้วย [@help-2606ae51] | ห้ามส่ง |
| 10 | LOCATION | ที่ตั้งเปลี่ยน | ส่งได้ |
| 11 | ROOM | ห้องเปลี่ยน | ส่งได้ |
| 13 | PERSON_NO | ผู้ถือครองเปลี่ยน | ส่งได้ |
| 14 | SHIFT_FACT | ค่าเสื่อมส่วนที่ผันแปรตามกะถูกคูณ [@help-6d3dde53] | ห้ามส่ง |
| 15 | SHUTDOWN | ค่าเสื่อมหยุด | ห้ามส่ง |

จำนวนกับลำดับนี้มาจากระบบรุ่น ECC ให้เทียบกับ `SE11` ของคุณ อีกสี่ช่องที่ AMS ส่งได้อยู่กลุ่มอื่น คือเลขป้าย serial number วันที่นับ และหมายเหตุการนับ

### ธง X บอกว่าตั้งใจแก้ช่องไหน

BAPI รับข้อมูลเป็นคู่ กลุ่มแรกคือค่า กลุ่มที่ชื่อลงท้ายด้วย X คือธง ใส่ X ที่ช่องไหน แปลว่าช่องนั้นมีค่าใหม่ ที่ต้องมีธงเพราะค่าว่างก็เป็นค่าใหม่ได้ [@ds-bapiupdate]

| ค่าของ ROOM | ธงของ ROOM | แปลว่า |
|---|---|---|
| W-02 | X | เปลี่ยนห้องเป็น W-02 |
| W-02 | ว่าง | ไม่ได้สั่งแก้ ห้องเดิมยังอยู่ |
| ว่าง | X | ล้างห้อง |
| ว่าง | ว่าง | ไม่ได้สั่งแก้ |

ลืมธงแล้วห้องไม่เปลี่ยน ยังพอเห็นได้เร็ว ที่แย่กว่าคือวนใส่ X ให้ครบทุกช่องเพราะขี้เกียจพิมพ์ แบบนั้นคือสั่งล้างทุกช่องที่ไม่ได้ใส่ค่า รวมทั้ง cost center

รายการที่ AMS ส่งมาจึงมีช่อง fields บอกชื่อช่องที่ตั้งใจแก้ เช่น `location,room` แล้ว class ชื่อ ZCL_AMS_CHANGE_MESSAGE เปลี่ยนชื่อเป็นธงให้เอง ในโค้ดนี้ให้ดูสองจุด จุดแรกคือชื่อที่ไม่ได้อนุญาตถูกปฏิเสธตรงไหน จุดที่สองคือค่ากับธงของช่องเดียวกันเขียนติดกันเสมอ

```abap ams/abap/src/zcl_ams_change_message.clas.abap
  SPLIT to_upper( change-fields ) AT `,` INTO TABLE mt_fields.
  LOOP AT mt_fields INTO DATA(lv_field).
    IF NOT line_exists( it_allowed[ table_line = lv_field ] ).
      RAISE EXCEPTION TYPE zcx_ams_change MESSAGE e002(zams) WITH lv_field change-kind.
    ENDIF.
...
METHOD to_bapi.
  " The only way into the BAPI: a field that is not in this list cannot be changed by AMS.
  LOOP AT mt_fields INTO DATA(lv_field).
    CASE lv_field.
      WHEN `LOCATION`.
        rs_bapi-time-location = change-location.
        rs_bapi-timex-location = abap_true.
      WHEN `ROOM`.
        rs_bapi-time-room = change-room.
        rs_bapi-timex-room = abap_true.
...
      WHEN `COUNTED_ON`.
        rs_bapi-inventory-date = change-counted_on.
        rs_bapi-inventoryx-date = abap_true.
...
    ENDCASE.
  ENDLOOP.
  IF rs_bapi-timex IS NOT INITIAL.        " these three are kept in intervals and need a first day
    rs_bapi-time-from_date = change-effective_on.
    rs_bapi-timex-from_date = abap_true.
  ENDIF.
ENDMETHOD.
```

- **ไม่มี SHUTDOWN อยู่ในโค้ดเลย** ค่าจะไปถึง BAPI ได้ทาง to_bapi ทางเดียว ช่องที่ไม่มี WHEN ของตัวเองจึงไม่มีวันถูกส่ง ถ้าวันหนึ่งมีคนอยากเพิ่ม เขาต้องมาเขียนตรงนี้ และคนตรวจโค้ดจะเห็น
- **ห้องว่างเป็นคำสั่งได้** ถ้าย้ายจาก W-02 ไป OFFICE โดยไม่ระบุห้อง AMS จะส่งชื่อ room มาพร้อมค่าว่าง ห้องเก่าจึงถูกล้าง ถ้าไม่ส่งชื่อมาด้วย W-02 จะติดไปกับที่ตั้งใหม่
- **วันเริ่มใส่ให้เอง** ที่ตั้ง ห้อง และผู้ถือครองเก็บเป็นช่วงวันที่ แตะช่องไหนก็ต้องมี FROM_DATE ส่วนเลขป้ายกับวันที่นับไม่ได้เก็บเป็นช่วง

ก่อนถึงตรงนี้ method format_like_sap แปลงค่าให้เหมือนที่ฐานข้อมูลเก็บแล้ว เช่น เป็นตัวพิมพ์ใหญ่ และเติมศูนย์ให้เลขสินทรัพย์ ไม่เช่นนั้น w-02 กับ W-02 จะดูเหมือนคนละห้อง

ช่องไหนส่งได้ยังขึ้นกับงานด้วย AMS แก้ทะเบียนด้วยเหตุสามอย่าง แต่ละอย่างเป็นหนึ่ง method ของ ZCL_AMS_ASSET_CHANGE ซึ่งส่งรายชื่อช่องของตัวเองไปเป็น it_allowed

| Method | ใช้เมื่อ | รับช่อง |
|---|---|---|
| move | ย้ายที่ หรือเปลี่ยนผู้ถือครอง | location, room, holder_no |
| tag | ติดป้ายหรือแก้ serial number | tag_no, serial_no |
| count | ปิดรอบนับ | counted_on, count_note |

คู่มือ Asset Accounting บทที่ 22 วางไว้เป็นฟังก์ชันสามตัว เพราะเรียกผ่าน RFC เล่มนี้ AMS เข้ามาทาง OData ซึ่งเรียก class ได้ตรง ๆ จึงเหลือ class เดียว

รายการย้ายที่แถมเลขป้ายมาด้วยจะถูกปฏิเสธทั้งรายการ ถ้าตัดช่องที่เกินทิ้งเงียบ ๆ AMS จะเข้าใจว่าเลขป้ายเปลี่ยนแล้ว

### ลองส่ง SHUTDOWN

เปิด SAP จำลองในหน้าต่างแรกด้วย `npm run mock-sap` ในโฟลเดอร์ ams ถ้าเปิดค้างมาจากบทก่อน ให้ปิดด้วย Ctrl+C แล้วเปิดใหม่ เพราะปฏิทินของมันเดินหน้าได้อย่างเดียว จากนั้นเปิด bash อีกหน้าต่าง (บน Windows ใช้ Git Bash) แล้ววางชุดนี้หนึ่งครั้ง ใช้ได้ถึงขั้นที่ 4

```
curl -s -X POST http://localhost:8000/sim/day -d '{"date":"2027-02-15"}'; echo
S=http://localhost:8000/sap/opu/odata/sap/ZAMS_CHANGE_V1_SRV
TOKEN=$(curl -s -u AMSRFC01:demo -c jar -D - -o /dev/null -H 'X-CSRF-Token: Fetch' $S/ |
  tr -d '\r' | sed -n 's/^x-csrf-token: //p')
ASSET='"company_code":"1000","asset_no":"000000200012","sub_no":"0000"'
send() {
  curl -s -u AMSRFC01:demo -b jar -H "X-CSRF-Token: $TOKEN" -H 'Accept: application/json' \
    -H 'Content-Type: application/json' -d "{$ASSET,$1}" $S/ChangeSet |
    grep -oE '"(code|test_run)"[^}]*'
}
rows() {
  curl -s -X POST http://localhost:8000/sim/state -d '{"asset":"200012-0"}' | grep -o '"anlz":[^]]*' |
    grep -oE '"(bdatu|adatu|raumn)":"[^"]*"' | paste -d' ' - - -
}
```

บรรทัดแรกเลื่อนปฏิทินของ SAP จำลองไปวันที่ย้าย ต้องขึ้น `{"day":"20270215"}` ที่เหลือเตรียมคำสั่งไว้สองตัว คำสั่ง send ส่งหนึ่งรายการเข้าบริการแล้วพิมพ์เฉพาะท้ายคำตอบ ส่วน rows พิมพ์แถวใน `ANLZ` ของเครื่องเชื่อม เรื่อง TOKEN กับไฟล์ jar อยู่บทที่ 9 ถ้าจะเริ่มใหม่ ให้ปิดแล้วเปิด SAP จำลอง แล้ววางชุดนี้อีกครั้ง

ทีนี้ลองส่งแบบเดียวกับโปรแกรมในต้นบท

```
MOVE='"kind":"MOVE","effective_on":"2027-02-15T00:00:00"'
send "$MOVE"',"message_id":"T1","fields":"room,shutdown","room":"W-02"'
```

```
"code":"ZAMS/002","message":{"lang":"en","value":"Field SHUTDOWN is not allowed in a message of kind MOVE"
```

ZAMS/002 คือข้อความ 002 ของ ZAMS ซึ่งเป็น message class (ชุดข้อความของโปรแกรม) ที่เราเขียนเอง บริการคั่นชื่อกับเลขด้วยขีดแบบนี้ทุกข้อ โค้ดปฏิเสธก่อนเรียก BAPI ทะเบียนจึงไม่ถูกแตะ พิมพ์ rows ดูได้ ต้องยังมีแถวเดียวที่เป็น W-01

ถ้านักพัฒนาในต้นบทได้คำตอบนี้ เขาจะรู้ตัวตั้งแต่ส่งครั้งแรก ไม่ต้องรอให้บัญชีมาเจอตอนรันค่าเสื่อม

## ขั้นที่ 2 อ่านและตรวจก่อนเขียน

สมมติว่าบัญชีเปิดช่วงใหม่ตั้งแต่ 01.03.2027 ไว้ล่วงหน้า เพื่อเปลี่ยนหน่วยงานที่ดูแลเครื่อง (ช่อง Resp. cost center) ช่วงใหม่ลอกห้อง W-01 ติดมาด้วย (คู่มือ Asset Accounting บทที่ 7) จากนั้นรายการย้ายวันที่ 15.02.2027 ของ AMS ก็มาถึง เราบอก BAPI แค่วันเริ่ม มันจึงน่าจะแก้เฉพาะช่วงที่ครอบวันนั้น ถ้าเขียนลงไปเลยจะได้แบบนี้

| ช่วงใน `ANLZ` | ห้องก่อนเขียน | ห้องหลังเขียน |
|---|---|---|
| 01.01.1900 ถึง 14.02.2027 | W-01 | W-01 |
| 15.02.2027 ถึง 28.02.2027 | W-01 | W-02 |
| 01.03.2027 ถึง 31.12.9999 | W-01 | W-01 |

พอถึงวันที่ 1 มีนาคม SAP จะบอกว่าเครื่องกลับไปอยู่ W-01 ทั้งที่ไม่มีใครยก ส่วน AMS จดไว้แล้วว่าส่งสำเร็จ ฟังก์ชันจึงต้องอ่านให้ครบแล้วตัดสินก่อนเรียก BAPI

```abap ams/abap/src/zcl_ams_asset_change.clas.abap
METHOD change.
  mo_message = NEW #( is_change = is_change it_allowed = it_allowed ).
...
  " 1 What does SAP have now?
  DATA(ls_asset) = find_asset( rs_change-effective_on ).
  " 2 Equal already, on this day and in the last interval: nothing to write
  DATA(lv_write) = xsdbool( mo_message->different_field( ls_asset ) IS NOT INITIAL
                   OR mo_message->different_field( find_asset( ls_asset-last_from ) ) IS NOT INITIAL ).
  IF lv_write = abap_true.
    " 3 Check what the BAPI may not check, 4 change
    check_place( ls_asset ).
    call_bapi( ).
  ENDIF.
  IF rs_change-test_run = abap_true.
    mo_sap->rollback( ).
    RETURN.
  ENDIF.
  " 5 Commit, 6 read again
  ls_done = save( lv_write ).
  rs_change = with_answer( is_change = rs_change is_done = ls_done ).
ENDMETHOD.
...
  " Only the older interval would change. The place of today would stay as it is.
  IF ls_timex IS NOT INITIAL AND is_asset-last_from > ls_change-effective_on.
    RAISE EXCEPTION TYPE zcx_ams_change MESSAGE e003(zams)
```

ท่อนที่ตัดออกตอนต้นคือการถามว่าเคยทำรายการนี้แล้วหรือยัง (บทที่ 9) ท่อนล่างมาจาก check_place

- **ตอนอ่าน ตรวจสิทธิ์ด้วย** ถ้าไม่มีทะเบียน ตอบ `AA 001` ถ้าไม่มีสิทธิ์แก้ asset class นั้น ตอบ `AA 048` เรายืมเลขข้อความของ SAP มาใช้ AMS จึงแปลคำตอบแบบเดียวกัน ไม่ว่าเราหรือ BAPI เป็นคนปฏิเสธ
- **ตอนเทียบ เทียบสองวัน** คือวันที่ย้ายกับวันเริ่มของช่วงสุดท้าย ถ้าเทียบวันที่ย้ายวันเดียว ทะเบียนที่เป็น W-02 ในเดือนกุมภาพันธ์แต่เป็น W-05 ตั้งแต่ 01.03.2027 จะถูกตอบว่าเสร็จแล้ว ทั้งที่ห้องล่าสุดไม่ตรง
- **ที่ตั้งต้องมีใน plant ของทะเบียน** เราไม่พบเอกสารที่บอกว่า BAPI ตรวจให้ โค้ดจึงดูใน `T499S` เอง ถ้าไม่มี ตอบ `00 058`
- **ช่วงที่ใหม่กว่าดูเฉพาะช่องที่เก็บเป็นช่วง** ตัวแปร ls_timex คือธงของกลุ่มนั้น ถ้าว่าง เช่น ลงวันที่นับ จะมีช่วงใหม่กว่ากี่ช่วงก็ไม่เกี่ยว

ใน AMS รายการที่ถูกปฏิเสธเพราะช่วงใหม่กว่าขึ้นแบบนี้

```shot
id: b05-newer
caption: บัญชีเปิดช่วงตั้งแต่ 01.03.2027 ไว้ก่อน รายการย้ายวันที่ 15.02.2027 จึงไม่ถูกเขียน
tag: ภาพจากแอปตัวอย่าง ข้อมูลสมมติ
images:
  - {file: 05-newer.png, alt: "รายการส่ง SAP ของเครื่องเชื่อมจุด สถานะ SAP ไม่รับ เพราะมีช่วงที่ตั้งที่เริ่มหลังวันที่ย้าย", w: 700, marks: [{x: 17, y: 35.6, n: 1}, {x: 73, y: 62, n: 2}, {x: 88, y: 93.1, n: 3}]}
notes:
  - "AMS แปลข้อความเป็นงานที่ต้องทำ และบอกว่าใครต้องทำ"
  - "ห้องใน SAP ยังเป็นของเดิม ฟังก์ชันหยุดก่อนเรียก BAPI"
  - "ข้อความเต็มจากฟังก์ชันของเรา มีวันเริ่มของช่วงที่ขวาง"
```

เครื่องอยู่ที่ W-02 จริง บัญชีจึงทำใน `AS02` สองอย่าง คือเปิดช่วง W-02 ตั้งแต่ 15.02.2027 และแก้ห้องในช่วงที่เริ่ม 01.03.2027 เป็น W-02 เสร็จแล้วผู้ดูแลระบบ AMS กด ส่งซ้ำ ที่ท้ายหน้านี้ รายการเดิมไปอีกรอบด้วยเลขเดิมและวันที่เดิม คราวนี้ฟังก์ชันอ่านแล้วตรงทั้งสองวัน จึงตอบว่าเสร็จโดยไม่ต้องเขียน

จอนี้ไม่ให้เลือกวันที่อื่น เพราะถ้าส่งด้วยวันที่ 01.03.2027 แทน ช่วง 15 ถึง 28.02.2027 ใน SAP จะยังเป็น W-01

ข้อที่ว่าที่ตั้งต้องมีใน plant ของทะเบียน คุณลองเองได้ เครื่องเชื่อมอยู่ plant 1000 ให้ส่งมันไป WH01 ซึ่งเป็นที่ตั้งของคลังบางนาใน plant 1100

```
send "$MOVE"',"message_id":"T1","fields":"location,room","location":"WH01","room":""'
```

```
"code":"00/058","message":{"lang":"en","value":"Entry 1000 WH01  does not exist in T499S (check entry)"
```

รายการที่ถูกปฏิเสธไม่ถูกจำไว้ เลข T1 จึงยังใช้ส่งรอบต่อไปได้

## ขั้นที่ 3 เขียน แล้วอ่านกลับ

BAPI ตอบว่าสำเร็จยังไม่ได้แปลว่าค่าเปลี่ยนแล้ว ยังพลาดได้อีกสองแบบ

- **ลืมสั่ง commit** BAPI แค่เตรียมงานเขียนไว้ คนเรียกต้องสั่ง commit เอง งานนั้นจึงถูกเขียนจริง [@help-4dd3cf7c] ถ้าลืม สิ่งที่เตรียมไว้จะไม่ถูกเขียน [@abap-750-commit] และไม่มี error ให้เห็น
- **ช่องถูกปิด** ทีม config กำหนดไว้ใน screen layout ว่า asset class ไหนแก้ช่องไหนได้ ถ้าช่องถูกปิด SAP จะไม่รับค่าใหม่ ข้อความ `AIST 001` ที่ควรเตือนก็ตั้งให้ไม่ขึ้นได้ [@ds-aist-001]

การเรียก BAPI อยู่ไฟล์เดียว ไม่มีกติกาปนอยู่ในนี้ ค่ากับธงส่งไปเป็นคู่

```abap ams/abap/src/zcl_ams_change_sap.clas.abap
METHOD zif_ams_change_sap~change_asset.
  CALL FUNCTION 'BAPI_FIXEDASSET_CHANGE'
    EXPORTING
      companycode        = iv_company_code
      asset              = iv_asset_no
      subnumber          = iv_sub_no
      generaldata        = is_bapi-general
      generaldatax       = is_bapi-generalx
      inventory          = is_bapi-inventory
      inventoryx         = is_bapi-inventoryx
      timedependentdata  = is_bapi-time
      timedependentdatax = is_bapi-timex
    IMPORTING
      return             = rs_return.
ENDMETHOD.
```

method commit ในไฟล์เดียวกันเรียก `BAPI_TRANSACTION_COMMIT` โดยใส่ wait เป็น X เสมอ แล้วส่ง RETURN กลับมาให้ตรวจ เพราะงานเขียนยังล้มได้ตอน commit [@abap-750-commit] ส่วนกติการอบ ๆ การเรียกอยู่ใน ZCL_AMS_ASSET_CHANGE ท่อนบนคือท้ายของ call_bapi ท่อนล่างคือ check_result ซึ่งทำงานหลัง commit

```abap ams/abap/src/zcl_ams_asset_change.clas.abap
  IF ls_return-type CA 'EA'.
    mo_sap->rollback( ).                  " also gives back the lock on the asset
    refuse( ls_return ).
  ENDIF.
...
METHOD check_result.
  DATA(lv_field) = mo_message->different_field( find_asset( mo_message->change-effective_on ) ).
  IF lv_field IS INITIAL.
    RETURN.
  ENDIF.
  " SAP said yes but did not take the value. The message is not done, so a repetition has to try again.
  mo_sap->remove_message( mo_message->change-message_id ).
  mo_sap->commit( ).
  RAISE EXCEPTION TYPE zcx_ams_change MESSAGE e004(zams)
```

- **E กับ A คือไม่สำเร็จ** ให้ rollback ก่อนตอบ เพื่อทิ้งสิ่งที่ BAPI เตรียมไว้และคืนล็อกของทะเบียน [@abap-750-rollback] ส่วนคำเตือนชนิด W นับว่าผ่าน และโค้ดไม่ได้ส่งคำเตือนนั้นไปให้ AMS เห็น
- **ไม่ใส่ wait แล้วจะฟ้องผิด** SAP กำหนดให้ BAPI ฝากงานเขียนไว้กับ update task ซึ่งลงมือเขียนตอน COMMIT WORK [@help-4d5b102b] ถ้าไม่รอ โปรแกรมเดินต่อทันทีหลัง commit [@abap-750-commit] แล้วอาจอ่านได้ W-01 ทั้งที่ SAP กำลังเขียน W-02 อยู่
- **อ่านกลับ ณ วันที่ย้าย** ใช้ find_asset ตัวเดียวกับตอนอ่านครั้งแรก ถ้าค่าไม่ตรง โค้ดลบเลขรายการที่จำไว้เพื่อให้ส่งซ้ำได้ แล้วตอบ ZAMS/004 พร้อมชื่อช่องที่ SAP ไม่รับ

### ลองก่อนโดยไม่บันทึก

`BAPI_FIXEDASSET_CREATE1` ที่ใช้สร้างทะเบียนมีพารามิเตอร์ TESTRUN แต่ตัวที่ใช้แก้ไม่มี [@ds-bapi-create1; @ds-bapi-change] เราจึงทำเอง รายการที่มี test_run เป็น X จะเรียก BAPI แล้ว rollback ใช้ตอนต่อกับระบบใหม่ครั้งแรก หรือตอนสงสัยว่าสิทธิ์ครบไหม

```
W02='"fields":"location,room","location":"WELD","room":"W-02"'
send "$MOVE,$W02"',"message_id":"T1","test_run":"X"'
rows
```

```
"test_run":"X","done":"","written":"","changed_at":""
"bdatu":"99991231" "adatu":"19000101" "raumn":"W-01"
```

คำตอบไม่มี error ช่อง done ว่าง และ `ANLZ` ยังมีแถวเดียว แปลว่า BAPI รับแล้ว และเราถอนออกเรียบร้อย แต่มีสองเรื่องที่ลองแบบนี้แล้วไม่รู้

- ถ้าค่าใน SAP ตรงอยู่แล้ว BAPI จะไม่ถูกเรียก ให้ลองด้วยค่าที่ต่างจากเดิม
- ถ้าช่องถูกปิดไว้โดยไม่มีข้อความเตือน ผลก็ยังออกมาว่าผ่าน เพราะการอ่านกลับเกิดหลัง commit

### ลงจริง

```
send "$MOVE,$W02"',"message_id":"T1"'
rows
```

```
"test_run":"","done":"X","written":"X","changed_at":"2027-02-15T18:57:16"
"bdatu":"99991231" "adatu":"20270215" "raumn":"W-02    "
"bdatu":"20270214" "adatu":"19000101" "raumn":"W-01    "
```

done เป็น X แปลว่าอ่านกลับแล้วค่าตรง written เป็น X แปลว่ามีการเขียนจริง ช่วงเก่าจบวันที่ 14.02.2027 และยังเป็น W-01 ช่วงใหม่เริ่มวันที่ 15.02.2027 ถ้าเห็นแถวเดียวที่เป็น W-02 แปลว่าประวัติโดนทับ ให้ดูว่าวันที่ย้ายไปถึง FROM_DATE ไหม ส่วนเวลาใน changed_at มาจากนาฬิกาของเครื่องที่รัน ของคุณจึงเป็นเลขอื่น ช่องว่างหลัง W-02 คือที่เหลือของช่องที่ยาว 8 ตัว

พิมพ์สองบรรทัดเดิมอีกครั้งโดยเปลี่ยน T1 เป็น T2 จะได้ done เป็น X แต่ written ว่าง และยังมีสองแถวเท่าเดิม เพราะขั้นที่ 2 เห็นว่าค่าตรงอยู่แล้ว

ใน AMS รายการเดียวกันของเครื่องเชื่อมขึ้นแบบนี้ (ส่งไปสามครั้งเพราะอะไร อยู่บทที่ 9)

```shot
id: b05-message
caption: รายการย้ายเครื่องเชื่อมจุดใน AMS หลัง SAP ตอบว่าเสร็จ
tag: ภาพจากแอปตัวอย่าง ข้อมูลสมมติ
images:
  - {file: 05-message.png, alt: "รายการส่ง SAP ของเครื่องเชื่อมจุด สถานะส่งแล้ว ค่าที่ส่งกับค่าใน SAP ตรงกัน", w: 700, marks: [{x: 35, y: 35.8, n: 1}, {x: 73, y: 62, n: 2}, {x: 27, y: 82, n: 3}]}
notes:
  - "ขึ้นได้เมื่ออ่านกลับแล้วค่าตรงเท่านั้น"
  - "หน้านี้ถาม SAP ตอนเปิด ไม่ใช่ค่าที่จำไว้"
  - "วันที่ที่กลายเป็น FROM_DATE คือวันที่ย้ายจริง ไม่ใช่วันที่ส่ง"
```

## ขั้นที่ 4 ลงวันที่นับ

กลุ่ม INVENTORY มีแค่สามช่อง คือ DATE, NOTE และ INCLUDE_IN_LIST [@ds-feglg011] สองช่องแรกคือวันที่นับกับเลขรอบ ช่องที่สามคือเครื่องหมาย Include asset in inventory list เก็บที่ `ANLA-INKEN` ทะเบียนที่ไม่มีเครื่องหมายนี้จะไม่ขึ้นในรายการตรวจนับของ SAP [@ds-inken]

กลุ่มนี้เล็กจนน่าใส่ X ให้ครบ แต่ถ้าใส่ครบโดยไม่ส่งค่าของช่องที่สาม ก็เท่ากับสั่งล้างเครื่องหมาย วันที่นับจะลงถูกทุกใบ แต่ปีหน้าทะเบียนทุกใบที่ AMS เคยส่งจะหายจากรายการของ SAP เราจึงมี unit test ที่ระบุว่าอะไรต้องไปถึง BAPI ไม่ขาดและไม่เกิน

```abap ams/abap/src/zcl_ams_asset_change.clas.testclasses.abap
METHOD day_of_the_count.
  DATA(ls_change) = ms_move.
  ls_change-kind = 'COUNT'.
  ls_change-fields = 'counted_on,count_note'.
  ls_change-counted_on = '20271125'.
  ls_change-count_note = 'CR-2027-01'.
  mo_sap->asset-last_from = '20270401'.                   " newer intervals do not matter here
  NEW zcl_ams_asset_change( mo_sap )->count( ls_change ).
  " INCLUDE_IN_LIST has no mark: without it the asset would drop out of the inventory list of SAP
  cl_abap_unit_assert=>assert_equals( act = mo_sap->sent exp = VALUE zif_ams_change_sap=>ty_bapi(
    inventory  = VALUE #( date = '20271125' note = 'CR-2027-01' )
    inventoryx = VALUE #( date = abap_true note = abap_true ) ) ).
ENDMETHOD.
```

test เทียบทั้ง structure ถ้าวันหน้ามีคนเพิ่มธงให้ช่องอื่น test นี้จะแดงทันที

วันที่ที่ส่งคือวันที่มีคนเห็นของ เครื่องเชื่อมถูกนับวันที่ 25.11.2027 แต่รอบนับปิดและส่งวันที่ 01.12.2027 (บทที่ 18) ลองส่งแบบเดียวกัน

```
curl -s -X POST http://localhost:8000/sim/day -d '{"date":"2027-12-01"}'; echo
COUNT='"kind":"COUNT","effective_on":"2027-11-25T00:00:00","fields":"counted_on,count_note"'
send "$COUNT"',"message_id":"T3","counted_on":"2027-11-25T00:00:00","count_note":"CR-2027-01"'
curl -s -X POST http://localhost:8000/sim/state -d '{"asset":"200012-0"}' |
  grep -oE '"(inken|ivdat|invzu)":"[^"]*"'
rows
```

```
{"day":"20271201"}
"test_run":"","done":"X","written":"X","changed_at":"2027-12-01T18:57:16"
"inken":"X"
"ivdat":"20271125"
"invzu":"CR-2027-01     "
"bdatu":"99991231" "adatu":"20270215" "raumn":"W-02    "
"bdatu":"20270214" "adatu":"19000101" "raumn":"W-01    "
```

สามบรรทัดกลางเริ่มจาก `ANLA-INKEN` ที่ยังเป็น X แล้วตามด้วยวันที่นับกับเลขรอบ ส่วน `ANLZ` ยังมีสองแถว เพราะวันที่นับไม่เปิดช่วงใหม่

```shot
id: b05-count
caption: วันที่นับของเครื่องเชื่อมจุดใน AMS หลังปิดรอบนับ
tag: ภาพจากแอปตัวอย่าง ข้อมูลสมมติ
images:
  - {file: 05-count.png, alt: "รายการส่ง SAP ของวันที่ตรวจนับ มีช่อง Last inventory on และ Inventory note", w: 700, marks: [{x: 45.5, y: 78.8, n: 1}, {x: 81.5, y: 78.8, n: 2}]}
notes:
  - "ใน SAP เก็บได้วันเดียว รอบหน้าจะทับ ประวัติทุกรอบอยู่ใน AMS"
  - "บริการอ่านทะเบียนไม่ได้ส่งสองช่องนี้มา ที่รู้ว่าค่าลงแล้วเพราะฟังก์ชันใน SAP อ่านกลับให้"
```

## ขั้นที่ 5 ทดสอบกติกาโดยไม่ต้องมี SAP

กรณีที่น่ากลัวที่สุดคือ SAP ตอบรับแต่ไม่เปลี่ยนค่า และเป็นกรณีที่สั่งให้เกิดในระบบจริงได้ยาก ZCL_AMS_ASSET_CHANGE จึงไม่เรียก SAP เอง แต่ขอผ่าน interface ZIF_AMS_CHANGE_SAP ซึ่งมีเก้า method เช่น find_asset, change_asset และ commit ตอนใช้จริง constructor หยิบ ZCL_AMS_CHANGE_SAP มาใส่ให้ ตอนทดสอบเราส่งตัวแทนที่มีทะเบียนใบเดียวอยู่ในหน่วยความจำเข้าไปแทน

```abap ams/abap/src/zcl_ams_asset_change.clas.testclasses.abap
  IF is_bapi-timex-room = abap_true AND ignores_room = abap_false.
    ms_new_asset-room = is_bapi-time-room.
  ENDIF.
...
METHOD yes_without_a_change.
  mo_sap->ignores_room = abap_true.
  cl_abap_unit_assert=>assert_equals( act = refusal( ) exp = `ZAMS/004` ).
  cl_abap_unit_assert=>assert_initial( mo_sap->messages ).    " so that a repetition tries again
ENDMETHOD.
```

ท่อนบนอยู่ในตัวแทน พอเปิดสวิตช์ ignores_room มันจะตอบว่าสำเร็จแต่ไม่เปลี่ยนห้อง ท่อนล่างคือ test ที่ยืนยันว่าเราจับได้ รันทุกข้อด้วย `npm run abap:test` ในโฟลเดอร์ ams

```
...
ZCL_AMS_ASSET_CHANGE: running ltcl_change->yes_without_a_change
ZCL_AMS_ASSET_CHANGE: running ltcl_change->test_run_writes_nothing
ZCL_AMS_ASSET_CHANGE: running ltcl_change->serial_number
ZCL_AMS_ASSET_CHANGE: running ltcl_change->day_of_the_count
...
ZCL_AMS_CHANGE_MESSAGE: running ltcl_message->all_seven_fields
ZCL_AMS_CHANGE_MESSAGE: running ltcl_message->forbidden_field
```

สอง class นี้มี test รวม 26 ข้อ ถ้ามีข้อที่ไม่ผ่าน การรันจะหยุดที่ข้อนั้นพร้อม error ถ้าไล่จนจบโดยไม่มี error แปลว่าผ่านหมด ตัวแทนที่ครบทั้งเก้า method อยู่ต้นไฟล์เดียวกับสองท่อนข้างบน ส่วนวิธีใส่ test และรันใน SAP อยู่บทที่ 6

## ขั้นที่ 6 สร้างใน SAP แล้วลองกับทะเบียนทดสอบ

SAP จำลองทำตามที่เราเข้าใจว่า BAPI ทำ ของจริงอาจไม่เหมือนกัน จึงต้องลองใน SAP หนึ่งรอบก่อนเปิดบริการให้ AMS

### สร้าง object ตามลำดับ

ทุกตัวอยู่ใน ams/abap/src คัดลอกลง package ZAMS ในระบบพัฒนาตามลำดับนี้ เพราะตัวหลังอ้างถึงตัวหน้า

| ลำดับ | Object | หน้าที่ |
|---:|---|---|
| 1 | Message class ZAMS สร้างใน `SE91` | ข้อความของเราแปดข้อ 001 ถึง 008 |
| 2 | ZCX_AMS_CHANGE | exception ที่พาเลขข้อความไปด้วย |
| 3 | ตาราง ZAMS_MESSAGE กับฟังก์ชัน Z_AMS_MESSAGE_ADD | จำว่ารายการไหนทำแล้ว |
| 4 | ZIF_AMS_CHANGE_SAP | interface รวมทุกอย่างที่ต้องขอจาก SAP |
| 5 | ZCL_AMS_CHANGE_MESSAGE | แปลงรายการของ AMS เป็นค่ากับธงของ BAPI |
| 6 | ZCL_AMS_CHANGE_SAP | อ่านตารางและเรียก BAPI ตัวจริง |
| 7 | ZCL_AMS_ASSET_CHANGE | หกขั้นของการแก้หนึ่งครั้ง |

- **ลำดับ 1** ตัวข้อความอยู่ในไฟล์ zams.msag.xml ในไฟล์เขียน `&amp;1` ให้พิมพ์ `&1`
- **ลำดับ 2** เป็น exception วางทั้งไฟล์ใน `SE24` ไม่ได้ วิธีใส่อยู่ท้ายบทที่ 2 หัวข้อ ตั้งชื่อให้เดาได้ว่าเป็นอะไร
- **ลำดับ 3** วิธีสร้างอยู่บทที่ 9 หัวข้อ ตารางที่ใช้จำ กับขั้นที่ 2 เปิดไปทำสองที่นั้นก่อนแล้วกลับมา เหตุผลค่อยอ่านตอนถึงบทนั้น
- **ไฟล์ที่มีคำว่า testclasses** ยังไม่ต้องใส่ บทที่ 6 จะใส่ให้ทุก class พร้อมกัน

### ลองย้ายหนึ่งครั้ง

ตอนนี้ class อยู่ในระบบพัฒนาที่เดียว ถ้าที่นั่นมีทะเบียนให้ลอง ทำต่อได้เลย ถ้าไม่มี ให้ทำบทที่ 6 รอบแรกก่อน พอ class ขึ้นไปถึงระบบทดสอบแล้วจึงกลับมาทำหัวข้อนี้กับหัวข้อถัดไปที่นั่น

1. ใน `SE80` คลิกขวาที่ ZCL_AMS_ASSET_CHANGE เลือก Test > Test [@help-9167d406] แล้วกด Instance ถ้าถามค่า IO_SAP ให้เว้นว่าง [@help-9167d3f7] class จะหยิบตัวจริงมาใช้
2. เลือก method MOVE กด Execute ใส่ค่าใน IS_CHANGE ช่องเดียวกับที่ส่งในขั้นที่ 3 แต่เป็นค่าของทะเบียนทดสอบ แล้วกด Execute อีกครั้ง [@help-9167d3fd] ครั้งแรกใส่ TEST_RUN เป็น X
3. ลงจริงโดยเว้น TEST_RUN ว่าง ใช้ MESSAGE_ID ที่มีตัวหนังสือ เช่น T-1 และไม่ซ้ำทุกครั้ง เพราะเลขล้วนเป็นเลขที่ AMS จะออกเอง ถ้าสำเร็จ DONE ใน RS_CHANGE เป็น X ถ้าถูกปฏิเสธ จอขึ้นชื่อ exception กับข้อความ [@help-9167d3fd]
4. ให้บัญชีเปิด `AS03` ดูช่วงของที่ตั้ง และเทียบค่าเสื่อมใน `AW01N` ก่อนกับหลัง ต้องเท่ากัน

### ลองให้ครบสิบเอ็ดข้อ

เจ็ดข้ออยู่ในคู่มือ Asset Accounting บทที่ 22 ทำให้ครบ แล้วเพิ่มสี่ข้อนี้

| ลองอะไร | ต้องเห็นอะไร |
|---|---|
| ย้ายทะเบียนที่มีค่าใน Cost Center และ Resp. cost center | ช่วงใหม่มีสองค่านี้เท่าเดิม |
| ลงวันที่นับ asset class ละหนึ่งใบ เลือกใบที่ติ๊ก Include asset in inventory list ถ้า class ไหนมีเลขย่อย ให้ลองเลขย่อยด้วย | วันที่ลงแล้วและยังติ๊กอยู่ทุกใบ class ไหนไม่รับ (ZAMS/004 หรือ `AIST 001`) ให้ทีม config เปิดช่องตั้งแต่ตอนนี้ ไม่ต้องไปเจอเอาวันปิดรอบนับ (บทที่ 18) |
| ให้ทีม config ปิดช่อง Room ใน asset class ของทะเบียนทดสอบ แล้วย้าย | ห้ามได้คำตอบว่าเสร็จ ต้องได้ ZAMS/004 หรือ `AIST 001` |
| เปิด `ST05` จับคำสั่ง SQL ระหว่างย้ายหนึ่งครั้ง | ไม่มีการเขียน `ANLA` หรือ `ANLZ` ก่อน COMMIT WORK |

ข้อสุดท้ายต้องลองเพราะเอกสารบอกแค่ว่า BAPI ต้องเขียนผ่าน update task [@help-4d5b102b] เราไม่พบเอกสารที่ยืนยันว่า `BAPI_FIXEDASSET_CHANGE` ทำตาม ถ้าเห็นมันเขียนก่อน commit ให้หยุดไว้ก่อน เพราะวิธีกันลงซ้ำของบทที่ 9 อาศัยข้อนี้

## ผลไม่ถูก ไล่หาที่ไหนก่อน

| อาการหรือข้อความ | มักเป็นเพราะ | ทำอย่างไร |
|---|---|---|
| ZAMS/002 Field … is not allowed | AMS ส่งช่องนอกเจ็ดช่อง หรือส่งผิดงาน เช่น เลขป้ายในการย้าย | แก้ที่ AMS อย่าเพิ่มชื่อใน it_allowed เพื่อให้ผ่านไปก่อน |
| ZAMS/003 … has a newer interval | มีช่วงที่เริ่มหลังวันที่ย้าย | ถ้าห้องของ AMS ถูก บัญชีแก้ใน `AS02` ให้ครบทุกช่วง แล้วกด ส่งซ้ำ (ขั้นที่ 2) ถ้าห้องใน SAP ถูก กด ยกเลิกรายการ |
| ZAMS/004 SAP did not take … | ช่องถูกปิดใน screen layout ของ asset class | ทีม config เปิดช่อง แล้วกด ส่งซ้ำ |
| ZAMS/004 เป็นบางครั้ง ทั้งที่ค่าใน SAP ถูกแล้ว | commit ไม่ได้ใส่ wait | ดู method commit ใน ZCL_AMS_CHANGE_SAP |
| ย้ายไปที่ที่ไม่มีห้อง แต่ห้องเก่ายังอยู่ | fields ไม่มีคำว่า room | AMS ต้องส่งทั้งสองชื่อทุกครั้งที่ย้าย |
| Cost center หรือ Asset shutdown เปลี่ยน | คนแก้ใน `AS02` หรือโปรแกรมอื่นเรียก BAPI ตรง ๆ | class นี้แก้สองช่องนั้นไม่ได้ `S_ALR_87012037` บอกว่า user ไหนแก้ช่องไหน (คู่มือ Asset Accounting บทที่ 22) |

ข้อความที่มาจาก SAP เอง เช่น มีคนเปิดทะเบียนค้าง อยู่ในภาคผนวก B

::: check ก่อนไปบทต่อไป
- ส่ง shutdown แล้วได้ ZAMS/002 และทะเบียนไม่เปลี่ยน
- ส่งแบบ test_run แล้ว `ANLZ` มีแถวเท่าเดิม ลงจริงเพิ่มหนึ่งแถว ส่งซ้ำไม่เพิ่มอีก
- ลงวันที่นับแล้ว `ANLA-INKEN` ยังเป็น X
- เปิด Where-used list [@help-d18019b3] ของ `BAPI_FIXEDASSET_CHANGE` ใน `SE37` แล้วเจอโปรแกรมของคุณแค่ ZCL_AMS_CHANGE_SAP
- ลองใน SAP ครบสิบเอ็ดข้อ และค่าเสื่อมใน `AW01N` เท่าเดิม
:::
