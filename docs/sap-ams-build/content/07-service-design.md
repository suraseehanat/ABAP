# ออกแบบบริการใน SEGW

สมมติว่าบริษัทเปิดใช้ AMS ด้วยโปรแกรมอ่านของแอปตัวทดลอง เช้าวันจันทร์ที่ 11 มกราคม 2027 ผู้ดูแลระบบ AMS กดอ่านทะเบียนทั้งบริษัทเป็นครั้งแรก ไม่กี่วินาทีก็จบ SAP ตอบ 200 ไม่มี error จอขึ้นว่าอ่านได้ 10 ทะเบียน ผลเป็น ครบ

สายวันเดียวกัน ผู้ดูแลอาคารสำนักงานเปิดหน้าโน้ตบุ๊ก 14 นิ้ว เจอคำว่า "ยังไม่ได้อ่านจาก SAP" แต่พอบัญชีเปิดดูใน SAP โน้ตบุ๊กมีทะเบียนตามปกติ และทั้งบริษัทมี 14 ทะเบียน ไม่ใช่ 10

```shot
id: b07-half
caption: ผลของโปรแกรมที่อ่านแค่หน้าแรก จอบอกว่าครบ แต่ขาดไปสี่ทะเบียน
tag: ภาพจากแอปตัวอย่าง ข้อมูลสมมติ
images:
  - {file: 07-half.png, alt: "ตารางรอบอ่าน อ่านทะเบียนทั้งบริษัทเมื่อ 11.01.2027 08:00 ได้ 10 ผลคือครบ", t: หน้าผลการอ่านจาก SAP, w: 440, marks: [{x: 71, y: 76, n: 1}]}
  - {file: 07-lost.png, alt: "หน้าเครื่องของโน้ตบุ๊ก 14 นิ้ว สถานะทางบัญชีเป็น ยังไม่ได้อ่านจาก SAP", t: หน้าเครื่องของโน้ตบุ๊ก, w: 250, marks: [{x: 74, y: 78, n: 2}]}
notes:
  - "โปรแกรมนับเท่าที่ได้มา จึงไม่รู้ว่าขาด"
  - "เลข 320015-0 อยู่ในหน้าที่สอง ซึ่งไม่มีใครขอ"
```

สิทธิ์ไม่ได้ขาด บริการก็ไม่ได้เสีย มันส่งทะเบียนทีละหน้า หน้าละ 10 แล้ววางลิงก์ของหน้าถัดไปไว้ท้ายคำตอบ ในช่องชื่อ `__next` โปรแกรมอ่านของแอปตัวทดลองหยิบหน้าแรกแล้วจบ ไม่ได้ดูช่องนี้

แอปในโฟลเดอร์ ams อ่านครบอยู่แล้ว ภาพนี้ได้จากการตัด `__next` ทิ้งก่อนคำตอบถึง AMS ส่วนรอบอ่านแรกของจริงอยู่ในบทที่ 20 เริ่มตีห้าวันอังคารที่ 12 และได้ครบทั้ง 14 ทะเบียน

บทนี้ออกแบบบริการทั้งสี่ตัวที่ AMS ใช้ เขียน method ที่ส่งทะเบียนทั้งบริษัท ให้ AMS อ่านจนถึงหน้าสุดท้าย แล้วเพิ่มช่องให้ครบตามที่ AMS ต้องใช้โดยไม่ต้องเปิดบริการรุ่นใหม่ วิธีกด `SEGW` ตั้งแต่สร้าง project จนเปิดใช้อยู่ในบทที่ 1 แล้ว บทนี้บอกเฉพาะส่วนที่เพิ่ม

## ก่อนเริ่มต้องมีอะไรพร้อม

| ต้องมี | ใครเตรียม | ถ้าขาด |
|---|---|---|
| ZCL_AMS_ASSET_READER ที่อ่านทั้งบริษัทได้ | คุณเอง (บทที่ 3) | ทำขั้นที่ 1 กับ 2 ไปก่อนได้ |
| Project ZAMS_ASSET_V1 ที่ถามทีละใบได้แล้ว | คุณเอง (บทที่ 1) | กลับไปทำบทนั้นก่อน บทนี้เขียนต่อจากของเดิม |
| Package ZAMS | คุณเอง (บทที่ 2) | สร้างแบบ Local Object ไปก่อนได้ แต่ย้ายไประบบทดสอบไม่ได้ |
| SAP จำลองที่เพิ่งเปิดใหม่ด้วย `npm run mock-sap` | คุณเอง (บทที่ 2) | ลองคำสั่งในบทนี้ไม่ได้ |

ถ้า SAP จำลองเปิดค้างมาจากบทก่อน ให้กด Ctrl+C แล้วเปิดใหม่ ปฏิทินของมันอาจเลยไปถึงปลายปีแล้ว ซึ่งบริษัทมีทะเบียนมากกว่า 14 ใบ

## ขั้นที่ 1 แยกเป็นสี่บริการตามสิทธิ์

บริการตัวเดียวใส่ entity set ได้หลายชุด และเปิดใช้ครั้งเดียวจบ หลายคนจึงเริ่มแบบนั้น ปัญหามาตอนให้สิทธิ์ เพราะ S_SERVICE (สิทธิ์เรียกบริการ) คุมเป็นรายบริการ [@help-bb2bfe50] ใครเรียกได้ก็เรียกได้ทุกชุดในนั้น วันที่โปรแกรมอื่นขออ่านแค่รหัสที่ตั้ง คุณจะต้องให้สิทธิ์เรียกบริการที่แก้ทะเบียนติดไปด้วย

| Project | Entity set | AMS เรียกเมื่อ | โค้ดตรวจ A_S_ANLKL |
|---|---|---|---|
| ZAMS_ASSET_V1 | AssetSet | ทุกเช้า และตอนกดอ่านใหม่ | ดู (03) |
| ZAMS_VALUE_V1 | PostedValueSet | บัญชียืนยันงวด (บทที่ 4) | ดู (03) |
| ZAMS_CODE_V1 | PlantSet, LocationSet, CostCenterSet | ทุกเช้า (บทที่ 8) | ไม่ตรวจ เพราะมีแต่รหัสกับชื่อ |
| ZAMS_CHANGE_V1 | ChangeSet | มีรายการรอส่ง (บทที่ 9) | เปลี่ยน (02) |

แยกแล้วยังเปิดใช้ทีละตัวได้ด้วย ช่วงแรกเปิดแค่สามตัวที่อ่าน ตัวที่เขียนรอจนบัญชีพร้อม และเมื่อตัวหนึ่งต้องเปลี่ยนรุ่น อีกสามตัวไม่ต้องขยับ

ตอนนี้คุณมีสองตัวแรกแล้ว แต่ ZAMS_VALUE_V1 จากบทที่ 4 ยังตอบไม่ได้ เพราะขาด class ที่จะเขียนในขั้นที่ 3 ของบทนี้ ส่วนสองตัวหลังจะสร้างในบทที่ 8 กับ 9

### ตั้งชื่อไม่ให้โดนตัด

ชื่อ class ใน ABAP ยาวได้ 30 ตัว [@abap-750-naming] `SEGW` เติม ZCL_ หน้าชื่อ project และ _DPC_EXT ต่อท้าย รวม 12 ตัว เหลือให้ชื่อ project แค่ 18 ตัว ยาวกว่านั้นส่วนท้ายจะหาย ตัวอย่างในเอกสารของ SAP คือ project ZSALES_ORDER_EXAMPLE ได้ class ชื่อ ZCL_ZSALES_ORDER_EXAMP_MPC [@help-c972141b]

คู่มือ Asset Accounting บทที่ 21 ยกตัวอย่างชื่อ ZAMS_POSTED_VALUES_V1 ซึ่งยาว 21 ตัว สามตัวที่เกินคือ _V1 พอดี วันที่เปิด V2 ชื่อ class ที่ระบบเสนอจึงน่าจะซ้ำกับรุ่นแรก เล่มนี้ใช้ ZAMS_VALUE_V1 แทน

ชื่อ entity set ก็มีเพดาน เพราะเอาไปตั้งเป็นชื่อ method ซึ่งยาวได้ 30 ตัวเหมือนกัน ถ้าเกิน ส่วนที่โดนตัดคือชื่อ entity set [@help-364e2251] หักคำว่า _GET_ENTITYSET แล้วเหลือ 16 ตัว ชื่อที่ยาวที่สุดของเราคือ PostedValueSet มี 14 ตัว

## ขั้นที่ 2 ตั้ง key ให้ชี้ได้แถวเดียว

ทุก entity type ต้องมี key [@help-bbdc2251] วิธีตรวจคือถามตัวเองว่า ถ้ารู้แค่ค่าของช่องพวกนี้ จะหยิบได้แถวเดียวเสมอไหม ถ้ายังได้สองแถว แปลว่าขาดไปหนึ่งช่อง

| Entity set | Key | เหตุผล |
|---|---|---|
| AssetSet | company_code, asset_no, sub_no, key_date | เครื่องเดียวกันคนละวันอาจอยู่คนละห้อง จึงต้องมี key_date |
| PostedValueSet | company_code, asset_no, sub_no, area, fiscal_year, period | ทะเบียนใบเดียวมียอดทุกงวด และทุก area |
| PlantSet | plant | รหัส plant ไม่ซ้ำกันทั้งระบบ |
| LocationSet | plant, location | รหัสที่ตั้งเดียวกันใช้ได้หลาย plant |
| CostCenterSet | controlling_area, cost_center, valid_to | เลขเดียวมีได้หลายช่วงเวลา จึงต้องมี valid_to (บทที่ 8) |
| ChangeSet | message_id | AMS ตั้งเลขให้รายการละเลข (บทที่ 9) |

ถ้าไม่มี key_date เครื่องเชื่อมจุด 200012-0 จะมีที่อยู่ (URL ของแถว) เดียว แต่มีสองคำตอบ คือห้อง W-01 ก่อนวันที่ 15.02.2027 กับ W-02 ตั้งแต่วันนั้น โปรแกรมที่จำแถวด้วยที่อยู่จะเอาคำตอบของวันหนึ่งไปทับอีกวันหนึ่ง

ดู key ที่ตั้งไว้ได้จาก $metadata ซึ่งเป็นหน้าที่บอกโครงของบริการ ลองกับ ZAMS_CODE_V1 ใน SAP จำลอง คำสั่งในบทนี้พิมพ์ในหน้าต่างที่สอง ในโฟลเดอร์ ams และเขียนสำหรับ bash (บน Windows ใช้ Git Bash)

```
curl -s -u AMSRFC01:demo \
  'http://localhost:8000/sap/opu/odata/sap/ZAMS_CODE_V1_SRV/$metadata' | grep '<Key>'
```

```
<Key><PropertyRef Name="plant"/></Key>
<Key><PropertyRef Name="plant"/><PropertyRef Name="location"/></Key>
<Key><PropertyRef Name="controlling_area"/><PropertyRef Name="cost_center"/>
     <PropertyRef Name="valid_to"/></Key>
```

ได้หนึ่งบรรทัดต่อหนึ่ง entity type ตรงกับแถวที่ 3 ถึง 5 ของตาราง บรรทัดสุดท้ายตัดให้พอดีหน้ากระดาษ

## ขั้นที่ 3 รับเฉพาะคำถามที่ตอบได้

บทที่ 1 ถามทีละใบด้วย key ส่วนการถามทั้งบริษัทใช้ `$filter` บอกเงื่อนไข งานนี้อยู่ใน method อีกตัว ชื่อ ASSETSET_GET_ENTITYSET ให้ redefine แบบเดียวกับบทที่ 1 แต่คราวนี้คลิกขวาที่ GetEntitySet (Query) แทน GetEntity (Read)

Gateway แกะ URL ให้ แต่ไม่กรองให้ `$filter`, `$top`, `$skip`, `$orderby`, `$inlinecount` และ `$skiptoken` เป็นงานของโค้ดเราทั้งหมด [@help-30116c10] ถ้าโค้ดไม่อ่านตัวไหน คนเรียกก็ไม่รู้ เขาถามหาเฉพาะ plant 1100 แล้วได้ของทั้งบริษัทไป สถานะยังเป็น 200

ช่องติ๊กใน `SEGW` ก็พึ่งไม่ได้ เอกสารหน้าหนึ่งบอกว่าเป็นแค่คำอธิบายใน $metadata ไม่มีการตรวจตอนรัน [@help-97dc2251] อีกหน้ากลับเขียนว่าติ๊ก Requires Filter แล้วถามโดยไม่มี `$filter` ไม่ได้ [@help-b6dc2251] เราจึงติ๊กไว้ให้คนอ่าน แล้วปฏิเสธเองในโค้ด

```sapgui
id: b07-segw
caption: สี่ project ของ AMS เมื่อสร้างครบ และช่องติ๊กของ AssetSet แสดงบางคอลัมน์
tcode: SEGW
title: SAP Gateway Service Builder
body:
  - cols2:
      - - tree:
            - {t: ZAMS_ASSET_V1, i: 0}
            - {t: Data Model, i: 1}
            - {t: Entity Types, i: 2}
            - {t: Entity Sets, i: 2, n: 1}
            - {t: Service Implementation, i: 1}
            - {t: AssetSet, i: 2}
            - {t: GetEntity (Read), i: 3, leaf: true}
            - {t: GetEntitySet (Query), i: 3, leaf: true, n: 4}
            - {t: ZAMS_CHANGE_V1, i: 0}
            - {t: ZAMS_CODE_V1, i: 0}
            - {t: ZAMS_VALUE_V1, i: 0}
      - - table:
            sel: false
            cols: [{h: Name, w: 10}, {h: Entity Type Name, w: 14}, {h: Pageable, w: 9, n: 2}, {h: Requires Filter, w: 13, n: 3}]
            rows:
              - [AssetSet, Asset, "", X]
notes:
  - "ดับเบิลคลิกแล้วตารางด้านขวาจึงขึ้น"
  - "หมายถึง $top กับ $skip ไม่ใช่ $skiptoken บริการของเราไม่รับสองตัวนี้ จึงไม่ติ๊ก"
  - "ติ๊กไว้บอกคนเรียกว่าต้องส่ง $filter มา"
  - "คลิกขวาแล้วเลือก Go to ABAP Workbench"
```

ชื่อคอลัมน์มาจากเอกสารของ Service Builder [@help-b6dc2251] ความหมายของ Pageable มาจากคำอธิบายของ SAP เอง [@gh-odata-v2-annotations]

### โค้ดของ GET_ENTITYSET

method นี้เรียก class ใหม่สองตัว ให้สร้างก่อน ไม่อย่างนั้น Activate ไม่ผ่าน

1. ZCX_AMS_ASSET ต้องมีสาเหตุ wrong_filter (ข้อความคือ Filter not supported) ไฟล์ที่วางไว้ในบทที่ 3 มีแล้ว ถ้าเขียนเอง ให้เพิ่มตอนนี้
2. สร้าง ZCL_AMS_FILTER กับ ZCL_AMS_HTTP_ERROR ใน package ZAMS จากไฟล์ใน `ams/abap/src` ตัวแรกมี test มาด้วย 8 ข้อ วางแบบบทที่ 6
3. ตอนบันทึก SAP จะถามหา transport request ใบแรกปล่อยไปแล้วในบทที่ 6 จึงใส่อะไรเพิ่มไม่ได้ ให้กด Create Request เปิดใบใหม่แบบบทที่ 2 แล้วใช้ใบนี้ไปจนจบบทที่ 9
4. ใส่โค้ดนี้ใน ASSETSET_GET_ENTITYSET

ก่อนเรียก read_list โค้ดทำสองอย่าง คือหยิบค่าของสองช่องที่ต้องมี แล้วเช็กว่าไม่มีเงื่อนไขอื่นเหลืออยู่

```abap ams/abap/src/zcl_zams_asset_v1_dpc_ext.clas.abap
METHOD assetset_get_entityset.
  TRY.
      DATA(lo_filter) = NEW zcl_ams_filter( io_tech_request_context ).
      DATA(lv_company_code) = CONV anla-bukrs(
        lo_filter->value( iv_property = 'COMPANY_CODE' iv_length = 4 ) ).
      " 20270216 or 20270216000000
      DATA(lv_key_date) = CONV anlz-adatu( lo_filter->value( 'KEY_DATE' ) ).
      lo_filter->nothing_left( ).

      NEW zcl_ams_asset_reader( )->read_list(
        EXPORTING iv_company_code = lv_company_code
                  iv_key_date     = lv_key_date
                  iv_token        = io_tech_request_context->get_skiptoken( )
        IMPORTING et_assets       = DATA(lt_assets)
                  " SAP Gateway makes the __next link of it
                  ev_next_token   = es_response_context-skiptoken ).
    CATCH zcx_ams_asset INTO DATA(lx_asset).
      zcl_ams_http_error=>raise( lx_asset ).
  ENDTRY.
  et_entityset = CORRESPONDING #( lt_assets ).
ENDMETHOD.
```

- **อ่านทุกอย่างจาก io_tech_request_context** ตัวอย่างเก่าบนเว็บใช้ it_filter_select_options เอกสารปัจจุบันบอกว่าพารามิเตอร์ขาเข้าที่ไม่ได้ขึ้นต้นด้วย IO เลิกใช้แล้ว [@help-05fb2651] ชื่อช่องที่ได้จากตัวนี้เป็นชื่อใน structure [@help-0e9b2451] จึงเขียน COMPANY_CODE ตัวใหญ่
- **ห้าม CONV ก่อนดูความยาว** CONV ตัดส่วนที่เกินทิ้งโดยไม่เตือน คนที่ถามบริษัท 10001 จะได้ทะเบียนของบริษัท 1000 กลับไป จึงส่ง iv_length ไปให้ value ดูความยาวก่อน

การแกะ `$filter` แยกเป็น class ชื่อ ZCL_AMS_FILTER เพราะบริการที่อ่านทั้งสามตัวต้องตรวจแบบเดียวกัน ในนั้นมีสอง method คือ value หยิบค่าของช่องที่ต้องมี ส่วน nothing_left ปฏิเสธเงื่อนไขที่ไม่มีใครหยิบ

```abap ams/abap/src/zcl_ams_filter.clas.abap
METHOD value.
  READ TABLE mt_open INTO DATA(ls_filter) WITH KEY property = iv_property.
  IF lines( ls_filter-select_options ) = 1.
    DATA(ls_option) = ls_filter-select_options[ 1 ].
    IF ls_option-sign = 'I' AND ls_option-option = 'EQ'.
      rv_value = ls_option-low.
    ENDIF.
  ENDIF.
  IF rv_value IS INITIAL OR strlen( rv_value ) > iv_length.
    RAISE EXCEPTION TYPE zcx_ams_asset
      EXPORTING reason = zcx_ams_asset=>wrong_filter
                detail = |{ to_lower( iv_property ) } eq '...' is missing or too long|.
  ENDIF.
  DELETE mt_open WHERE property = iv_property.
ENDMETHOD.

METHOD nothing_left.
  LOOP AT mt_open INTO DATA(ls_filter).
    RAISE EXCEPTION TYPE zcx_ams_asset
      EXPORTING reason = zcx_ams_asset=>wrong_filter
                detail = to_lower( ls_filter-property ).
  ENDLOOP.
  IF mo_request->get_top( ) IS NOT INITIAL OR mo_request->get_skip( ) IS NOT INITIAL
  OR mo_request->get_orderby( ) IS NOT INITIAL
  OR mo_request->has_count( ) = abap_true OR mo_request->has_inlinecount( ) = abap_true.
...
  DATA(lo_filter) = mo_request->get_filter( ).
  IF lo_filter->get_filter_string( ) IS NOT INITIAL
  AND lo_filter->get_filter_select_options( ) IS INITIAL.
...
```

ส่วนที่ตัดออกทั้งสองที่คือการปฏิเสธแบบเดียวกับข้างบน ต่างกันแค่ข้อความ ซึ่งอยู่ในตารางของหัวข้อถัดไป

mt_open คือตารางเงื่อนไขที่ Gateway แกะจาก `$filter` หนึ่งแถวต่อหนึ่งช่อง ตัวอย่างส่วนใหญ่เอาตารางแบบนี้ไปใส่ WHERE … IN ตรง ๆ ซึ่งพังตอนที่ไม่มีใครส่งเงื่อนไขมา เพราะ IN กับตารางว่างแปลว่าเอาทุกแถว [@abap-750-seltab]

ตารางนี้ว่างได้อีกกรณี คือคนเรียกส่ง `$filter` มาแล้ว แต่ Gateway แกะเป็นตารางไม่ได้ เช่น ใช้ or ข้ามช่อง SAP จำลองให้ตารางว่างในกรณีนี้ ส่วนของจริงเอกสารไม่ได้บอก ถ้าโค้ดดูแค่ mt_open จะเข้าใจว่าไม่มีใครส่งเงื่อนไขมาเลย

AssetSet ไม่เป็นไร เพราะ value หา company_code ไม่เจอก็ปฏิเสธอยู่แล้ว แต่บริการรหัสของบทที่ 8 ไม่มีช่องบังคับ คนที่ขอแค่บางรหัสจะได้ทั้งตารางไปพร้อมสถานะ 200 การตรวจข้อสุดท้ายใน nothing_left จึงดู `$filter` ตัวเต็มที่ยังไม่ได้แกะด้วย [@help-239b2451] ถ้ามีคนส่งมาแต่ตารางว่าง แปลว่าแกะไม่ได้ ให้ปฏิเสธ

เมื่อปฏิเสธ เหตุผลจะผ่าน ZCL_AMS_HTTP_ERROR ซึ่งเลือกเลข HTTP ให้ บริการที่อ่านทั้งสามตัวใช้ร่วมกัน (no_accounts เป็นสาเหตุของบทที่ 4)

```abap ams/abap/src/zcl_ams_http_error.clas.abap
RAISE EXCEPTION TYPE /iwbep/cx_mgw_busi_exception
  EXPORTING
    textid            = /iwbep/cx_mgw_busi_exception=>business_error_unlimited
    message_unlimited = ix_asset->get_text( )
    http_status_code  = SWITCH #( ix_asset->reason
      WHEN zcx_ams_asset=>not_authorized THEN '403'
      WHEN zcx_ams_asset=>wrong_filter   THEN '400'
      WHEN zcx_ams_asset=>no_accounts    THEN '400'
      ELSE '404' ).
```

บทที่ 1 ใช้ message ซึ่งเป็นช่องความยาวจำกัด ตอนนี้เหตุผลมีรายละเอียดต่อท้าย จึงเปลี่ยนเป็น message_unlimited ที่เป็น string [@help-f2a12651] ให้แก้ CATCH ใน ASSETSET_GET_ENTITY มาเรียก class นี้ด้วย

ถึงตรงนี้เติม POSTEDVALUESET_GET_ENTITYSET ของบทที่ 4 ได้แล้ว โค้ดอยู่ใน `zcl_zams_value_v1_dpc_ext.clas.abap` หน้าตาเดียวกัน แต่มีช่องบังคับสี่ช่อง คือ company_code, area, fiscal_year และ period

จากนั้นเปิดใช้บริการนี้แบบบทที่ 1 ตอนกด Add Service ให้ใส่ package ZAMS อย่าเลือก Local Object ไม่อย่างนั้นบริการจะไม่ตามไประบบทดสอบ ส่วน request ใช้ใบที่เพิ่งเปิดได้เลย ยกเว้น Gateway อยู่คนละระบบ ต้องเปิดอีกใบที่ฝั่งนั้น (บทที่ 6)

เปิดใช้แล้วถามงวดที่ปิดแล้วหนึ่งงวด ยอดต้องเท่ากับผลจาก `SE24` ที่เก็บไว้ในบทที่ 4 ตัวอย่างคำถามอยู่ในขั้นที่ 5 ของบทนั้น

### ลองถามให้ผิด

ลองกับ SAP จำลองก่อน ตั้งตัวแปรสองตัวไว้ จะได้ไม่ต้องพิมพ์ซ้ำ

```
S=http://localhost:8000/sap/opu/odata/sap/ZAMS_ASSET_V1_SRV
F="company_code eq '1000' and key_date eq datetime'2027-01-11T00:00:00'"
curl -s -w '\n%{http_code}\n' -u AMSRFC01:demo -G $S/AssetSet -d '$format=json' \
  --data-urlencode "\$filter=$F and plant eq '1000'"
```

```
{"error":{"code":"SY/530","message":{"lang":"en","value":"Filter not supported: plant"}}}
400
```

ช่อง code ของ SAP จริงอาจเป็นค่าอื่น ตอนอ่าน AMS จึงแยกเหตุจากต้นประโยคใน value

จากนั้นเปลี่ยนคำถามให้ครบทุกแถวในตาราง ถ้าแถวไหนได้ 200 แปลว่ามีคำถามที่บริการข้ามไปเงียบ ๆ ส่วนแถวสุดท้ายถามบริการรหัส ให้เปลี่ยน $S/AssetSet เป็น $S/../ZAMS_CODE_V1_SRV/LocationSet และไม่ใช้ $F

| ถาม | ข้อความหลัง Filter not supported: |
|---|---|
| ไม่ใส่ key_date | key_date eq '...' is missing or too long |
| company_code eq '10001' | company_code eq '...' is missing or too long |
| company_code ge '1000' | company_code eq '...' is missing or too long |
| เพิ่ม plant eq '1000' | plant |
| เพิ่ม -d '$top=5' | $top, $skip, $orderby, $count, $inlinecount |
| LocationSet ด้วย plant eq '1000' or location eq 'WELD' | only name eq value, joined by and |

SAP จำลองรันโค้ดจาก `ams/abap/src` ไม่ใช่ของคุณ ให้ถามชุดเดียวกันในระบบพัฒนาด้วย `/IWFND/GW_CLIENT` (แถวสุดท้ายหลังจบบทที่ 8) พิมพ์เป็นบรรทัดเดียว ใส่ company code ของคุณ %20 คือเว้นวรรค

```
/sap/opu/odata/sap/ZAMS_ASSET_V1_SRV/AssetSet?$format=json&$filter=company_code%20eq%20'1000'
%20and%20key_date%20eq%20datetime'2027-01-11T00%3A00%3A00'
```

## ขั้นที่ 4 ส่งทีละหน้าด้วย $skiptoken

ถ้าส่งทั้งบริษัทในคำตอบเดียว บริษัทที่มี 14 ทะเบียนจะไม่มีปัญหา แต่ถ้ามีสามหมื่นใบ SAP ต้องเตรียมทั้งก้อนไว้ในหน่วยความจำก่อนส่ง และอาจตอบไม่ทัน เพราะ AMS รอคำตอบหนึ่งครั้งไม่เกิน 60 วินาที ให้บริการตัดเป็นหน้า ๆ เอง คนเรียกไม่ต้องคิดว่าขอเท่าไรถึงจะพอดี

**skiptoken** คือที่คั่นหนังสือ บริการเขียนไว้ว่าส่งถึงไหนแล้ว Gateway เอาไปแปะเป็นลิงก์ใน `__next` พอคนเรียกเปิดลิงก์นั้น บริการก็ได้ที่คั่นคืนมา [@help-05fb2651]

```flow
id: b07-pages
caption: อ่าน 14 ทะเบียนเมื่อหนึ่งหน้ามี 10 ที่คั่นเดินทางไปกลับหนึ่งรอบ
colW: 218
gapX: 56
gapY: 22
nodes:
  - {id: a1, at: [0, 0], t: "AMS ถามครั้งแรก", s: "$filter บริษัท 1000 ณ 11.01.2027", k: start}
  - {id: g1, at: [1, 0], t: "SAP Gateway", s: "แกะ URL", k: sap}
  - {id: r1, at: [2, 0], t: "read_list", s: "อ่าน 11 แถว ส่ง 10", k: proc}
  - {id: a2, at: [0, 1], t: "AMS เก็บ 10 แถว", s: "ยังมี __next จึงเรียกต่อ", k: ext}
  - {id: g2, at: [1, 1], t: "SAP Gateway", s: "ใส่ที่คั่นลงใน __next", k: sap}
  - {id: r2, at: [2, 1], t: "ที่คั่น", s: "000000310004-0000", k: doc}
  - {id: g3, at: [1, 2], t: "SAP Gateway", s: "แกะที่คั่นจาก URL", k: sap}
  - {id: r3, at: [2, 2], t: "read_list", s: "อ่านต่อจาก 310004-0 ได้ 4 แถว", k: proc}
  - {id: a4, at: [0, 3], t: "AMS มีครบ 14 แถว", s: "ไม่มี __next แล้ว หยุด", k: start}
  - {id: g4, at: [1, 3], t: "SAP Gateway", s: "ไม่ใส่ __next", k: sap}
  - {id: r4, at: [2, 3], t: "ไม่มีที่คั่น", s: "หมดแล้ว", k: doc}
edges:
  - [a1, g1]
  - [g1, r1]
  - [r1, r2, "", {o: b, i: t}]
  - [r2, g2, "", {o: l, i: r}]
  - [g2, a2, "", {o: l, i: r}]
  - [a2, g3, "", {o: b, i: l}]
  - [g3, r3]
  - [r3, r4, "", {o: b, i: t}]
  - [r4, g4, "", {o: l, i: r}]
  - [g4, a4, "", {o: l, i: r}]
```

ตัวอย่างในเอกสารของ SAP ใช้เลขแถวเป็นที่คั่น อ่านทั้งตารางทุกครั้งแล้วลบส่วนที่ไม่ใช้ทิ้ง [@help-50a32651] ถ้ามีคนสร้างหรือลบทะเบียนระหว่างสองหน้า เลขแถวจะเลื่อน แล้วบางใบจะมาซ้ำหรือโดนข้าม เราจึงใช้เลขสินทรัพย์ตัวสุดท้ายของหน้าแทน หน้าถัดไปคือเลขที่มากกว่านั้น ใบที่เพิ่งสร้างระหว่างสองหน้าอาจไม่ติดมารอบนี้ แต่ใบเดิมไม่มีใบไหนหาย

```abap ams/abap/src/zcl_ams_asset_reader.clas.abap
METHOD read_list.
  CLEAR: et_assets, ev_next_token.
  rights( )->check_company( iv_company_code ).

  SPLIT iv_token AT '-' INTO DATA(lv_after_no) DATA(lv_after_sub).
  DATA(lt_rows) = select_rows(
    iv_company_code = iv_company_code
    iv_key_date     = iv_key_date
    iv_after_no     = CONV #( lv_after_no )
    iv_after_sub    = CONV #( lv_after_sub )
    iv_rows         = page_size + 1 ).     " the row too many tells that there is a next page

  LOOP AT lt_rows INTO DATA(ls_row).
    IF sy-tabix > page_size.
      ev_next_token = |{ lt_rows[ page_size ]-asset_no }-{ lt_rows[ page_size ]-sub_no }|.
      EXIT.
    ENDIF.
...
```

อ่านเกินมาหนึ่งแถวเพื่อให้รู้ว่ายังมีต่อไหม ถ้าดูแค่ว่าหน้านี้เต็มหรือยัง บริษัทที่มีทะเบียนเต็มหน้าพอดีจะได้ `__next` ที่พาไปหน้าว่าง ส่วนครั้งแรกที่ยังไม่มีที่คั่น SPLIT จะได้ค่าว่างสองตัว ซึ่งเลขทุกใบมากกว่าค่าว่างอยู่แล้ว จึงไม่ต้องแยกกรณี

ท้าย SELECT มีเงื่อนไขที่เขียนพลาดกันง่าย

```abap ams/abap/src/zcl_ams_asset_reader.clas.abap
AND ( a~anln1 > @iv_after_no
   OR a~anln1 = @iv_after_no AND a~anln2 > @iv_after_sub )
ORDER BY a~anln1, a~anln2
INTO CORRESPONDING FIELDS OF TABLE @rt_rows
UP TO @iv_rows ROWS.
```

- **เทียบเลขย่อยด้วย** เราลองตั้งหน้าละ 7 กับทะเบียนของวันที่ 10.03.2027 หน้าแรกจบที่เครื่องเชื่อมจุด 200012-0 พอดี หน้าที่สองจึงต้องเริ่มที่แขนกล 200012-1 ถ้าเทียบแค่เลขหลัก แขนกลจะหายไปโดยไม่มี error
- **ต้องมี ORDER BY** ถ้าไม่สั่งเรียง ลำดับแถวไม่แน่นอน และแต่ละครั้งอาจไม่เหมือนกัน [@abap-750-orderby] ที่คั่นก็หมดความหมาย
- **7.50 ยังไม่มี OFFSET** ตัวอย่างในเว็บที่ใช้คำนี้เขียนสำหรับ 7.51 ขึ้นไป [@abap-751-offset]

ลองขอหน้าแรก แล้วดูแค่จำนวนแถวกับ `__next` (ตัวแปร S กับ F มาจากขั้นที่แล้ว)

```
curl -s -u AMSRFC01:demo -G $S/AssetSet -d '$format=json' --data-urlencode "\$filter=$F" \
  | node -p "const d = JSON.parse(require('fs').readFileSync(0)).d; [d.results.length, d.__next]"
```

```
[
  10,
  'http://localhost:8000/sap/opu/odata/sap/ZAMS_ASSET_V1_SRV/AssetSet?%24format=json
   &%24filter=company_code+eq+%271000%27+and+key_date+eq+datetime%272027-01-11T00%3A00%3A00%27
   &%24skiptoken=000000310004-0000'
]
```

ลิงก์จริงเป็นบรรทัดเดียว ในนั้นมี `$filter` ของเราอยู่ครบ Gateway คัดลอกให้เอง ยกเว้น `$skip` กับ `$top` [@help-05fb2651] คำถามของหน้าสองจึงเป็นวันเดียวกับหน้าแรกเสมอ แม้รอบอ่านจะข้ามเที่ยงคืน

::: tip หน้าละกี่ใบ
ในโค้ด page_size เป็น 500 ส่วน SAP จำลองตั้งไว้ 10 โดยตั้งใจ บริษัทที่มีไม่ถึง 500 ใบจะไม่เคยเห็นหน้าที่สองเลย โปรแกรมที่ลืมอ่าน `__next` จึงดูถูกต้องไปจนถึงวันที่มีคนสร้างใบที่ 501 ในระบบพัฒนาให้ลดเลขนี้ลงชั่วคราวจนได้อย่างน้อยสองหน้า (มีทะเบียนสามใบก็ลองได้ ตั้งหน้าละ 2) ถามใน `/IWFND/GW_CLIENT` แล้วแก้กลับก่อนส่ง transport

อย่าแก้ด้วยการเพิ่มเลขให้ใหญ่จนพอหน้าเดียว ปัญหาแค่ย้ายไปโผล่วันอื่น
:::

## ขั้นที่ 5 ให้ AMS อ่านจนหน้าสุดท้าย

ฝั่งคนเรียกมีกติกาข้อเดียว ยังเห็น `__next` แปลว่ายังไม่ครบ ไม่มีช่องอื่นในคำตอบที่บอกเรื่องนี้ โค้ดจึงวนถามจนกว่าตัวแปร next จะว่าง

```ts ams/server/sap/client.ts
/** All pages of a list. It gives back every row or an error, never a part. */
async function readList(path: string): Promise<any[]> {
  const rows: any[] = [], asked = new Set<string>();
  for (let next = path; next;) {
    if (asked.has(next)) throw new SapError('service', `SAP repeats the page ${next}`);
    asked.add(next);
    const page = await read(next);
    if (!Array.isArray(page.results)) throw new SapError('service', 'SAP answered without a list');
    rows.push(...page.results);
    next = page.__next ? pathOf(page.__next) : '';
  }
  return rows;
}
...
const pathOf = (link: string) => {
  const { pathname, search } = new URL(link, 'http://sap');
  return pathname + search;
};
```

- **ใช้ลิงก์ที่ได้มา อย่าประกอบเอง** ที่คั่นเป็นเรื่องภายในของบริการ วันหนึ่งทีม ABAP อาจเปลี่ยนรูปแบบ ถ้า AMS เปิดตามลิงก์ก็ไม่ต้องแก้อะไร
- **เอาแค่ส่วนหลังชื่อเครื่อง** ชื่อเครื่องใน `__next` คือชื่อที่ SAP รู้จักตัวเอง AMS อาจเข้าด้วยชื่อนั้นไม่ได้ และเราไม่อยากส่งรหัสผ่านไปยังที่อยู่ที่มากับคำตอบ
- **ได้ครบ หรือไม่ได้เลย** ถ้าหน้าที่สองล้ม ทั้งรอบถือว่าไม่สำเร็จ สำเนาเดิมยังอยู่ ส่วนรั้วอีกชั้นที่กันทะเบียนหายพร้อมกันหลายใบอยู่บทที่ 3

บริการที่ลืมอ่านที่คั่นจะส่งหน้าแรกซ้ำไปเรื่อย ๆ ตัวแปร asked กันไม่ให้ AMS วนไม่รู้จบ

AMS ใช้ readList กับทุก entity set ที่อ่าน ทั้งที่วันนี้มีแค่ AssetSet ที่แบ่งหน้า ส่วน PostedValueSet กับรหัสสามชุดยังตอบทีเดียวทั้งก้อน วันที่บริษัทมีทะเบียนหลายหมื่นใบ ฝั่ง SAP เริ่มแบ่งหน้าได้เลย โดยไม่ต้องแก้ AMS

ลองเรียกผ่านโค้ดของ AMS ในโฟลเดอร์ ams

```
node -e "import('./server/sap/index.ts').then(async m =>
  console.log((await m.sap.assets('1000', '2027-01-11')).length))"
```

ต้องได้ 14 จากนั้นปิด SAP จำลอง เปิดใหม่ด้วย `SAP_PAGE=3 npm run mock-sap` แล้วพิมพ์คำสั่งเดิม คราวนี้ข้อมูลมาห้าหน้า แต่ต้องได้ 14 เท่าเดิม

```shot
id: b07-first
caption: เรื่องสมมติของต้นบท หลังแก้โปรแกรมแล้ว รอบเช้าวันที่ 12.01.2027 อยู่เหนือรอบของเมื่อวาน
tag: ภาพจากแอปตัวอย่าง ข้อมูลสมมติ
images:
  - {file: 07-first.png, alt: "ตารางรอบอ่านทะเบียนทั้งบริษัท วันที่ 12.01.2027 ได้ 14 เปลี่ยน 4 วันที่ 11.01.2027 ได้ 10 เปลี่ยน 10 ผลเป็นครบทั้งสองรอบ", w: 520, marks: [{x: 71, y: 68.5, n: 1}, {x: 71, y: 83, n: 2}]}
notes:
  - "ได้ครบ 14 ใบ เลข 4 ในช่อง เปลี่ยน คือใบที่เพิ่งมาถึง"
  - "รอบเมื่อวานก็ขึ้นว่า ครบ คำนี้บอกแค่ว่าโปรแกรมอ่านจบโดยไม่มี error"
```

โปรแกรมรู้เองไม่ได้ว่าบริษัทมีกี่ใบ ก่อนเปิดใช้ให้นับแถวของ company code นี้ใน `ANLA` ด้วย `SE16` มาเทียบหนึ่งครั้ง

## ขั้นที่ 6 เพิ่มช่องโดยไม่เปลี่ยนรุ่น

โน้ตบุ๊กมีคนถือประจำ รหัสพนักงานของเขาอยู่ใน `ANLZ-PERNR` แต่ structure ของบทที่ 1 ยังไม่มีช่องนี้ ให้เพิ่มเหมือนว่าบริการเปิดใช้ไปแล้วและ AMS เรียกอยู่ทุกเช้า คนเรียกเดิมต้องไม่สะดุด

ก่อนเพิ่ม ให้ถามว่าใครควรเห็น รหัสพนักงานเป็นข้อมูลของคน ใครเรียกบริการนี้ได้จะเห็นว่าใครถืออะไรทั้งบริษัท ใน AMS แต่ละบทบาทเห็นไม่เท่ากัน (บทที่ 12)

1. ใน `SE11` เพิ่ม holder_no ต่อท้าย ZAMS_S_ASSET ใช้ data element PERNR_D แล้ว Activate
2. ใน `SEGW` เปิด ZAMS_ASSET_V1 คลิกขวาที่ entity type Asset เลือก Import > Properties [@help-97dc2251] เลือก HOLDER_NO แล้วแก้ชื่อเป็นตัวเล็ก ไม่ต้องติ๊ก Nullable เพราะช่องนี้ตอนว่างจะส่งเป็นเลขศูนย์แปดตัว ไม่ใช่ null
3. แก้ ZCL_AMS_ASSET_READER สองที่ โค้ดอยู่ใต้รูปถัดไป ถ้าใช้ไฟล์จาก `ams/abap/src` มาตั้งแต่บทที่ 3 ข้ามข้อนี้ได้ เพราะมีครบทุกช่องแล้ว
4. กด Generate Runtime Objects แล้วเปิด $metadata หนึ่งครั้ง Gateway เทียบโครงเก่ากับใหม่ตอนมีคนเปิดหน้านี้ ตอนถามข้อมูลมันไม่เทียบ [@help-b8fd2651]
5. ตอนย้ายขึ้นระบบถัดไป ซึ่งทำพร้อมกันทั้งสี่บริการหลังจบบทที่ 9 ให้ Basis ล้าง cache ของโครงด้วย `/IWBEP/CACHE_CLEANUP` [@help-6a06d8c4] เอกสารให้ทำทุกครั้งที่นำเข้า class ของโครงที่เปลี่ยน [@help-b8fd2651] ถ้า Gateway อยู่คนละระบบ ต้องล้างที่นั่นด้วยเมนู Goto > Cleanup of Model Cache (บทที่ 1)

```sapgui
id: b07-holder
caption: เพิ่ม holder_no ใน entity type Asset แสดง 5 จาก 14 ช่อง
tcode: SEGW
title: SAP Gateway Service Builder
body:
  - table:
      sel: false
      cols: [{h: Name, w: 16}, {h: Is Key, w: 7}, {h: Edm Core Type, w: 14}, {h: Max Length, w: 10}, {h: ABAP Field Name, w: 17}]
      rows:
        - [company_code, X, Edm.String, "4", COMPANY_CODE]
        - [key_date, X, Edm.DateTime, "", KEY_DATE]
        - [location, "", Edm.String, "10", LOCATION]
        - [room, "", Edm.String, "8", ROOM]
        - {c: [{v: holder_no, n: 1}, {v: "", n: 2}, {v: Edm.String, n: 3}, "8", {v: HOLDER_NO, n: 4}], sel: true}
notes:
  - "ชื่อที่คนเรียกเห็น ใช้แบบเดียวกับช่องอื่น"
  - "ห้ามเป็น key เพราะ key ที่เปลี่ยนทำให้ลิงก์เดิมใช้ไม่ได้ทั้งหมด"
  - "ใน SAP เป็นเลขล้วนแปดตัว (NUMC) แต่ออกไปเป็นข้อความ"
  - "ต้องตรงกับชื่อใน ty_asset"
```

ใน ZCL_AMS_ASSET_READER บรรทัดแรกเพิ่มในชนิด ty_asset บรรทัดหลังเพิ่มใน SELECT

```abap ams/abap/src/zcl_ams_asset_reader.clas.abap
holder_no         TYPE anlz-pernr,
...
z~pernr AS holder_no, z~bdatu AS valid_to,
```

method ใน _DPC_EXT ไม่ต้องแก้ เพราะ CORRESPONDING จับคู่ช่องตามชื่อ ข้อดีข้อนี้เป็นกับดักด้วย ถ้าพิมพ์ชื่อสองที่ไม่ตรงกัน จะไม่มี error แต่ทุกแถวจะไม่มีผู้ถือครอง

ฝั่ง AMS ต้องมีช่อง holder_no ในตาราง `ams_sap_asset` แล้วแก้โค้ดสองที่ในไฟล์เดียว ซึ่งในโฟลเดอร์ ams ทำไว้ให้แล้ว

- **เพิ่มชื่อช่องในรายการ ASSET** ช่องในรายการนี้ว่างได้ แต่ต้องมีอยู่ในคำตอบ ถ้าไม่ตรวจ วันที่ AMS ไปเจอบริการรุ่นที่ยังไม่มีช่องนี้ ทุกใบจะดูเหมือนผู้ถือครองเพิ่งเปลี่ยน
- **แปลงเลขศูนย์แปดตัวเป็น null** เลขนี้แปลว่าไม่มีคนถือ (คู่มือ Asset Accounting ภาคผนวก B) ถ้าไม่แปลง ทุกเครื่องจะมีผู้ถือครองรหัส 00000000

```ts ams/server/sap/convert.ts
const missing = ['sub_no', ...others].find(field => d[field] === undefined);
if (missing) throw new SapError('service', `${missing} is missing in the answer`);
...
const ASSET = [
  'asset_class', 'description', 'cost_center', 'plant', 'location', 'room', 'holder_no', 'tag_no',
...
holder_no: /^0*$/.test(d.holder_no) ? null : zeros(d.holder_no, 8),
```

สองบรรทัดแรกคือตัวตรวจ ใช้กับทุกชื่อใน ASSET จึงไม่ต้องแก้เมื่อเพิ่มช่อง

### SAP ไปก่อน AMS ตามหลัง

ลำดับนี้สลับไม่ได้ เราลองทั้งสองแบบกับ SAP จำลอง ใช้ทะเบียน 15 ใบของวันที่ 03.02.2027

| ใครไปก่อน | ผลของรอบอ่าน |
|---|---|
| SAP ส่งช่องที่ AMS ยังไม่รู้จัก | อ่าน 15 เปลี่ยน 0 AMS หยิบช่องตามชื่อ ช่องที่ไม่รู้จักจึงไม่มีผล |
| AMS รอช่องที่ SAP ยังไม่ส่ง | ไม่สำเร็จ ข้อความคือ holder_no is missing in the answer สำเนาของรอบก่อนยังอยู่ครบ และไม่มีใบไหนขึ้นว่าผู้ถือครองเปลี่ยน |

แบบหลังข้อมูลไม่ผิด แต่ AMS จะอ่านทะเบียนไม่ได้เลยจนกว่า SAP จะมีช่องนี้ ก่อนปล่อย AMS รุ่นใหม่ จึงให้เปิด $metadata ของระบบนั้นดูก่อน ต้องมีบรรทัดของช่องนี้

```
curl -s -u AMSRFC01:demo "$S/\$metadata" | grep holder_no
```

```
<Property Name="holder_no" Type="Edm.String" MaxLength="8" Nullable="false"/>
```

```shot
id: b07-holder-copy
caption: โน้ตบุ๊กหลังส่งมอบเมื่อ 01.02.2027 ช่องใหม่มาถึงหน้าเครื่องแล้ว
tag: ภาพจากแอปตัวอย่าง ข้อมูลสมมติ
images:
  - {file: 07-holder.png, alt: "การ์ดสำเนาจาก SAP ของโน้ตบุ๊ก 320015-0 ผู้ถือครอง 10000074", w: 300, marks: [{x: 60, y: 56, n: 1}]}
notes:
  - "มาจาก ANLZ-PERNR ของช่วงที่ครอบวันนี้ คนรับโน้ตบุ๊กคือ 10000074"
```

### เพิ่มอีก 12 ช่องให้ครบ 26

บริการเต็มมี 26 ช่อง ถึงตรงนี้ของคุณมี 14 ยังขาดช่องอย่างจำนวน วันที่รับมูลค่าครั้งแรก และแผนสิ้นปี ขาดช่องที่ AMS อ่านแม้ช่องเดียว AMS ก็ไม่รับคำตอบทั้งก้อน ถ้าไปต่อทั้งอย่างนี้ คำสั่ง `check-sap` ในบทที่ 10 จะขึ้นแบบนี้

```
FAIL  one asset
      service · first_acq_date is missing in the answer
```

ให้เพิ่มตอนนี้เลย ใช้ขั้นตอนเดียวกับ holder_no ทำรวดเดียวทั้ง 12 ช่องแล้ว Generate ครั้งเดียว ชื่อช่องกับ data element ดูในภาคผนวก A ของเล่มนี้ หรือในไฟล์ `zams_s_asset.tabl.xml` สามเรื่องนี้ต่างจาก holder_no

- **สองช่องไม่มี data element** ต้องใส่ชนิดเอง คือ quantity เป็น DEC ยาว 13 ทศนิยม 3 กับ orig_asset เป็น CHAR ยาว 17
- **สองช่องเป็นยอดเงิน** คือ plan_apc กับ plan_nbv ทำแบบบทที่ 4 ในแท็บ Currency/Quantity Fields ให้ใส่ Reference Table เป็น ZAMS_S_ASSET และ Reference Field เป็น CURRENCY
- **ช่องวันที่ที่ไม่ใช่ key ติ๊ก Nullable ทุกช่อง** รอบนี้คือ first_acq_date, dep_start และ plan_date เพราะวันที่ว่างต้องออกไปเป็น null

เสร็จแล้วนับช่องใน $metadata

```
curl -s -u AMSRFC01:demo "$S/\$metadata" | grep -o '<Property ' | wc -l
```

SAP จำลองตอบ 26 ในระบบพัฒนาให้เปลี่ยนชื่อเครื่องใน $S ส่วนหลัง -u ใส่แค่ชื่อ user ของคุณ แล้ว curl จะถามรหัสผ่านเอง ต้องได้ 26 เท่ากัน ค่าในแต่ละช่องมาจากไหนอยู่บทที่ 3

## เมื่อไรต้องเปิด V2

ถามข้อเดียว คนเรียกที่เขียนไว้เมื่อปีที่แล้วและไม่มีใครแก้ จะยังได้คำตอบที่ถูกไหม ถ้ายังถูกก็ใช้ V1 ต่อ ถ้าไม่ ให้เปิด V2 คู่มือ Asset Accounting บทที่ 21 บอกให้เปิด V2 เมื่อต้องเปลี่ยนช่อง ซึ่งไม่รวมการเพิ่มช่องต่อท้ายแบบในขั้นที่ 6

| สิ่งที่เปลี่ยน | V1 เดิม หรือ V2 |
|---|---|
| เพิ่มช่องที่คนเรียกไม่ต้องรู้ หรือเพิ่ม entity set | V1 [@help-90b81808] |
| เริ่มแบ่งหน้า ทั้งที่เดิมส่งทีเดียว | V1 [@help-d7e67089] คนเรียกต้องเตรียมรับ `__next` ตั้งแต่วันแรก แม้วันนี้ยังไม่มี |
| เปลี่ยนโค้ดข้างใน เช่น หลังอัปเกรดไปอ่าน CDS view (view ที่ SAP เตรียมไว้ให้อ่านแทนตาราง) แต่คำตอบเท่าเดิม | V1 |
| ลบช่อง เปลี่ยนชื่อ หรือเพิ่มช่องที่คนเรียกต้องส่งมา | V2 [@help-90b81808] |
| เปลี่ยน key หรือบังคับเงื่อนไขเพิ่ม | V2 |
| ช่องชื่อเดิมแต่ความหมายใหม่ เช่น plan_nbv จากแผนสิ้นปีเป็นยอดที่ลงแล้ว | V2 เพราะไม่มี error ให้ใครเห็น มีแต่ตัวเลขที่ผิด |

เราไม่พบเอกสารของ Gateway 7.50 ที่ลงรายการไว้แบบนี้ เอกสารสองฉบับที่อ้างในตารางเป็นกติกาที่ SAP ใช้กับบริการ OData ของผลิตภัณฑ์อื่น แถวที่ไม่มีเลขอ้างเป็นข้อสรุปของเล่มนี้

เมื่อถึงวันนั้น อย่าแก้ V1 ให้เปิดคู่กันจนย้ายเสร็จ

1. สร้าง project ZAMS_ASSET_V2 นำเข้า structure ตัวใหม่ ส่วน ZCL_AMS_ASSET_READER ใช้ตัวเดิมได้ เพราะกติกาการอ่านไม่ได้อยู่ในบริการ
2. เปิดใช้ แล้วขอ S_SERVICE ของชื่อใหม่ให้ AMSRFC01 (บทที่ 10) สิทธิ์ของ V1 ไม่ได้ครอบให้
3. ถามวันเดียวกันจากทั้งสองรุ่น จำนวนใบต้องเท่ากัน ช่องที่ไม่ได้ตั้งใจเปลี่ยนต้องตรงทุกใบ
4. เปลี่ยน AMS ใน `server/sap` ซึ่งเป็นโฟลเดอร์เดียวที่รู้จักชื่อบริการ เฝ้าดูรอบเช้าสองสามวัน แล้วจึงปิด V1

Gateway มีเลขรุ่นของตัวเองด้วย เขียนใน URL เป็น ;v=2 [@help-97422751] เล่มนี้ไม่ใช้ เพราะทุกรุ่นอยู่ใต้ ICF node เดียวกัน [@help-bb2bfe50] ปิด node ทีเดียวก็หยุดทุกรุ่น ถ้าแยก project จะเปิดปิดได้ทีละรุ่น และชื่อใน URL บอกตรง ๆ ว่าใครเรียกรุ่นไหนอยู่

## ผลไม่ถูก ไล่หาที่ไหนก่อน

| อาการ | ดูที่ไหนก่อน | มักเป็นเพราะ |
|---|---|---|
| จำนวนที่อ่านได้เท่ากับ page_size พอดี | ในคำตอบมี `__next` ไหม | คนเรียกไม่ได้อ่านหน้าต่อไป |
| เลขย่อยบางตัวหายไป เลขหลักอยู่ครบ | ใบสุดท้ายของหน้าก่อน | WHERE เทียบแค่ `ANLA-ANLN1` |
| AMS ขึ้นว่า SAP repeats the page | get_skiptoken ในโค้ดของบริการ | ไม่ได้ส่งที่คั่นให้ read_list ทุกหน้าจึงเหมือนกัน |
| 400 key_date … is missing or too long ทั้งที่ส่งครบ | ค่าใน mt_open ด้วย debugger | รูปแบบวันที่ที่ Gateway แกะให้ โค้ดรับทั้ง 20270216 และแบบมีเวลาต่อท้าย เอกสารไม่บอกว่าระบบของคุณส่งแบบไหน |
| ข้อความว่า method ... not implemented | method GET_ENTITYSET ใน _DPC_EXT | ยังไม่ได้ redefine หรือยังไม่ Activate |
| ช่องใหม่มีใน $metadata แต่ค่าว่างทุกแถว | ชื่อช่องใน ty_asset กับ structure | ชื่อไม่ตรง CORRESPONDING จึงข้าม |
| AMS ขึ้นชื่อช่องแล้วตามด้วย is missing in the answer | $metadata ของระบบที่ AMS ต่ออยู่ | ยังเพิ่มช่องไม่ครบ 26 หรือ AMS รุ่นใหม่ไปก่อน SAP |
| ช่องใหม่มีในระบบพัฒนา แต่ไม่มีในระบบทดสอบ | cache ของโครงในระบบทดสอบ | ยังไม่ได้ล้างหลังนำเข้า transport |

::: check ก่อนไปบทต่อไป
- ถามผิดทั้งหกแบบในขั้นที่ 3 แล้วได้ 400 ทุกแบบ
- เปิด SAP จำลองด้วย SAP_PAGE=3 แล้ว AMS ยังอ่านได้ 14
- ในระบบพัฒนา ลด page_size จนได้สองหน้า แล้วนับรวมได้เท่ากับแถวของบริษัทใน `ANLA`
- $metadata ในระบบพัฒนามี 26 ช่อง
- บอกได้ว่า entity set แต่ละตัว ถ้าตัด key ออกหนึ่งช่อง จะได้แถวไหนซ้ำ
:::
