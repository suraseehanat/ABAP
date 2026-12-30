# สัญญาของบริการทั้งหมด

เปิดภาคผนวกนี้ตอนเขียนโค้ดฝั่งหนึ่งแล้วต้องรู้ว่าอีกฝั่งเรียกช่องนั้นว่าอะไร ยาวเท่าไร หรือว่างได้ไหม และตอนเทียบว่าสิ่งที่สร้างไปครบหรือยัง ทุกตารางเก็บมาจากโค้ดในโฟลเดอร์ ams ส่วนเหตุผลอยู่ในบทที่บอกไว้ท้ายแถว

| อยากรู้ว่า | ไปที่หัวข้อ |
|---|---|
| ถามบริการไหน กรองด้วยอะไร และได้สถานะอะไรเมื่อไม่ผ่าน | [บริการ OData สี่ตัว](#sA-1) |
| ช่องนี้ชนิดอะไร มาจากไหนใน SAP ต้องตั้งอะไรเพิ่มไหม | [ช่องของทุก entity](#sA-2) |
| ต้องสร้างอะไรใน SAP ก่อน อะไรหลัง | [Object ใน SAP ตามลำดับที่สร้าง](#sA-3) |
| หน้าจอเรียกเส้นทางไหน ส่งอะไรไป และใครเรียกได้ | [API ของ AMS](#sA-4) |
| เครื่องจริงต้องตั้งค่าอะไร และห้ามมีค่าไหน | [ตัวแปรที่ตั้งได้](#sA-5) |
| จะใช้กับบริษัทของเรา ต้องแก้โค้ดตรงไหน | [ค่าของไทยแคบิเนตที่ต้องเปลี่ยน](#sA-6) |

## บริการ OData สี่ตัว

ชื่อบริการคือชื่อ project ต่อท้ายด้วย _SRV ที่อยู่เต็มคือ /sap/opu/odata/sap/ ตามด้วยชื่อบริการ เครื่องหมาย / แล้วจึงเป็นชื่อ entity set

| Project | Entity set | ตอบอะไร | Class ที่ทำงานจริง | บทที่ |
|---|---|---|---|---|
| ZAMS_ASSET_V1 | AssetSet | ทะเบียนใบเดียวหรือทั้งบริษัท ณ วันที่ถาม พร้อมแผนสิ้นปี | ZCL_AMS_ASSET_READER | [1](#ch-1),&nbsp;[3](#ch-3),&nbsp;[7](#ch-7) |
| ZAMS_VALUE_V1 | PostedValueSet | ยอดที่ลงแล้วถึงงวดที่ถาม ทะเบียนละหนึ่งแถว | ZCL_AMS_POSTED_VALUES | [4](#ch-4),&nbsp;[7](#ch-7) |
| ZAMS_CODE_V1 | PlantSet, LocationSet, CostCenterSet | รหัสทั้งตาราง | ZCL_AMS_CODES | [8](#ch-8) |
| ZAMS_CHANGE_V1 | ChangeSet | รับรายการแก้ทะเบียน และบอกผลของรายการที่เคยรับ | ZCL_AMS_ASSET_CHANGE | [5](#ch-5),&nbsp;[9](#ch-9) |

ตัวอย่างคำถามที่ใช้ได้ ของจริงพิมพ์ต่อกันเป็นบรรทัดเดียว และเติม `$format=json` ทุกครั้ง

```text
ZAMS_ASSET_V1_SRV/AssetSet(company_code='1000',asset_no='000000200012',
    sub_no='0000',key_date=datetime'2027-01-11T00:00:00')
ZAMS_ASSET_V1_SRV/AssetSet?$filter=company_code eq '1000'
    and key_date eq datetime'2027-01-11T00:00:00'
ZAMS_VALUE_V1_SRV/PostedValueSet?$filter=company_code eq '1000' and area eq '01'
    and fiscal_year eq '2026' and period eq '012'
ZAMS_CODE_V1_SRV/CostCenterSet
ZAMS_CHANGE_V1_SRV/ChangeSet('41')
```

ตัวที่รับคำถามคือ class ที่ `SEGW` สร้างให้ ชื่อ ZCL_ ต่อด้วยชื่อ project แล้วปิดด้วย _DPC_EXT มันตรวจคำถามก่อน แล้วเรียก class ในตารางมาหาคำตอบ

| Entity set | Key | ถามแถวเดียว | ถามเป็นชุด ต้องกรองด้วย | แบ่งหน้า |
|---|---|---|---|---|
| AssetSet | company_code, asset_no, sub_no, key_date | ได้ | company_code, key_date | หน้าละ 500 (ใน SAP จำลอง 10) ตาม `__next` |
| PostedValueSet | company_code, asset_no, sub_no, area, fiscal_year, period | ไม่ได้ | company_code, area, fiscal_year, period | ไม่แบ่ง |
| PlantSet | plant | ไม่ได้ | ห้ามกรอง | ไม่แบ่ง |
| LocationSet | plant, location | ไม่ได้ | ห้ามกรอง | ไม่แบ่ง |
| CostCenterSet | controlling_area, cost_center, valid_to | ไม่ได้ | ห้ามกรอง | ไม่แบ่ง |
| ChangeSet | message_id | ได้ ใช้ถามผลเดิม | ไม่ได้ | ไม่มี |

- **`$filter` รับแบบเดียว** คือ ชื่อช่อง eq ค่า ต่อกันด้วย and ใช้ or หรือตัวเทียบอื่นไม่ได้
- **ห้ามขาด ห้ามเกิน** ขาดช่องที่บังคับ มีช่องอื่นเพิ่มมา หรือค่ายาวเกินช่อง ไม่ผ่านทั้งนั้น
- **ห้ามใช้** `$top` `$skip` `$orderby` `$count` `$inlinecount`
- **period** ใส่ได้ 001 ถึง 016
- **แก้ข้อมูลได้ที่ ChangeSet ที่เดียว** ด้วย POST และต้องส่ง X-CSRF-Token กับ cookie ที่ได้มาคู่กัน (บทที่ 9)

| สถานะ | บริการตอบแบบนี้เมื่อ |
|---|---|
| 200 | อ่านได้ |
| 201 | ChangeSet รับรายการแล้ว |
| 400 | ถามผิดกติกาข้างบน (Filter not supported) ไม่มีบัญชีสินทรัพย์ของ area นั้น หรือ SAP ไม่รับรายการแก้ |
| 401 | ล็อกอินไม่ผ่าน |
| 403 | ขาดสิทธิ์ของ asset class ใดตัวหนึ่ง ขาดสิทธิ์เรียกบริการ หรือ token ใช้ไม่ได้แล้ว |
| 404 | ไม่มีทะเบียน ไม่มีที่ตั้งของวันนั้น ไม่มีแผนของปีนั้น หรือ ChangeSet ไม่เคยรับเลขที่ถาม |

สถานะเดียวมีได้หลายเหตุ ให้ดูข้อความที่มาด้วยกัน ภาคผนวก B บอกว่าแต่ละข้อความใครต้องแก้

## ช่องของทุก entity

- **ช่อง** ตัวหนาคือช่องที่เป็น key
- **Edm type** ตัดคำว่า Edm. ออก String 12 คือข้อความไม่เกิน 12 ตัว Decimal 13,2 คือเลขทั้งหมด 13 หลัก อยู่หลังจุด 2 หลัก
- **ใน `SE11`** คือ data element ตามด้วยชนิดของมัน แถวที่มีแต่ชนิดคือไม่มี data element ให้ใส่ชนิดกับความยาวเอง
- **Nullable** คือช่องที่ต้องติ๊กใน `SEGW` แถวที่ว่างไม่ต้องติ๊ก

ใน JSON ยอดเงินกับจำนวนมาเป็นข้อความ วันที่มาเป็น /Date(มิลลิวินาที)/ หรือ null (บทที่ 2) ช่องที่เป็นเลขอาจมาโดยไม่มีศูนย์นำหน้า AMS เติมให้ครบเอง (บทที่ 1)

ชนิดกับความยาวเทียบกับ ABAP Dictionary ของ ECC แล้ว [@ds-anla; @ds-anlz; @ds-anlb; @ds-anlc] ยกเว้นช่องที่มาจาก `ACDOCA` เพราะ ECC ไม่มีตารางนี้ ให้เปิด `SE11` ของคุณเทียบเอง

### Asset 26 ช่อง

Structure คือ ZAMS_S_ASSET ช่องที่ 1 ถึง 13 สร้างในบทที่ 1 ที่เหลือเพิ่มในบทที่ 7 ความหมายทางบัญชีอยู่ในภาคผนวก B ของคู่มือ Asset Accounting

AMS เก็บลงตาราง `ams_sap_asset` ในชื่อเดียวกัน มีสามช่องที่เปลี่ยนชื่อ คือ plan_date เป็น value_date, plan_apc เป็น apc และ plan_nbv เป็น nbv ส่วน key_date, orig_asset และ currency ไม่ได้เก็บ

| ที่ | ช่อง | Edm&nbsp;type | ใน `SE11` | Nullable | มาจาก | บทที่ |
|---:|---|---|---|---|---|---|
| 1 | **company_code** | String&nbsp;4 | BUKRS,&nbsp;CHAR&nbsp;4 |  | `ANLA-BUKRS` | [1](#ch-1) |
| 2 | **asset_no** | String&nbsp;12 | ANLN1,&nbsp;CHAR&nbsp;12 |  | `ANLA-ANLN1` | [1](#ch-1) |
| 3 | **sub_no** | String&nbsp;4 | ANLN2,&nbsp;CHAR&nbsp;4 |  | `ANLA-ANLN2` | [1](#ch-1) |
| 4 | **key_date** | DateTime | ADATU,&nbsp;DATS&nbsp;8 |  | วันที่ในคำถาม | [1](#ch-1),&nbsp;[7](#ch-7) |
| 5 | asset_class | String&nbsp;8 | ANLKL,&nbsp;CHAR&nbsp;8 |  | `ANLA-ANLKL` ใช้ตรวจสิทธิ์ด้วย | [3](#ch-3),&nbsp;[6](#ch-6) |
| 6 | description | String&nbsp;50 | TXA50_ANLT,&nbsp;CHAR&nbsp;50 |  | `ANLA-TXT50` | [1](#ch-1) |
| 7 | tag_no | String&nbsp;25 | INVNR_ANLA,&nbsp;CHAR&nbsp;25 |  | `ANLA-INVNR` | [1](#ch-1) |
| 8 | serial_no | String&nbsp;18 | AM_SERNR,&nbsp;CHAR&nbsp;18 |  | `ANLA-SERNR` | [1](#ch-1) |
| 9 | deactivation_date | DateTime | DEAKT,&nbsp;DATS&nbsp;8 | ติ๊ก | `ANLA-DEAKT` | [1](#ch-1) |
| 10 | cost_center | String&nbsp;10 | KOSTL,&nbsp;CHAR&nbsp;10 |  | `ANLZ-KOSTL` ช่วงที่คลุม key_date | [3](#ch-3) |
| 11 | plant | String&nbsp;4 | WERKS_D,&nbsp;CHAR&nbsp;4 |  | `ANLZ-WERKS` ช่วงเดียวกัน | [3](#ch-3) |
| 12 | location | String&nbsp;10 | STORT,&nbsp;CHAR&nbsp;10 |  | `ANLZ-STORT` ช่วงเดียวกัน | [3](#ch-3) |
| 13 | room | String&nbsp;8 | RAUMNR,&nbsp;CHAR&nbsp;8 |  | `ANLZ-RAUMN` ช่วงเดียวกัน | [3](#ch-3) |
| 14 | holder_no | String&nbsp;8 | PERNR_D,&nbsp;NUMC&nbsp;8 |  | `ANLZ-PERNR` ศูนย์ล้วนคือไม่มีคนถือ | [7](#ch-7) |
| 15 | quantity | Decimal&nbsp;13,3 | DEC&nbsp;13,3 |  | `ANLA-MENGE` | [7](#ch-7) |
| 16 | first_acq_date | DateTime | DZUGDAT,&nbsp;DATS&nbsp;8 | ติ๊ก | `ANLA-ZUGDT` | [7](#ch-7) |
| 17 | completeness | String&nbsp;1 | ANEQS,&nbsp;NUMC&nbsp;1 |  | `ANLA-ANEQS` ศูนย์คือกรอกครบ | [7](#ch-7) |
| 18 | orig_asset | String&nbsp;17 | CHAR&nbsp;17 |  | `ANLA-AIBN1` กับ `ANLA-AIBN2` คั่นด้วยขีด ว่างถ้าไม่ได้รับโอนมา | [3](#ch-3) |
| 19 | dep_key | String&nbsp;4 | AFASL,&nbsp;CHAR&nbsp;4 |  | `ANLB-AFASL` ของ area 01 ช่วงที่คลุม key_date | [3](#ch-3) |
| 20 | life_years | String&nbsp;3 | NDJAR,&nbsp;NUMC&nbsp;3 |  | `ANLB-NDJAR` แถวเดียวกัน | [3](#ch-3) |
| 21 | life_periods | String&nbsp;3 | NDPER,&nbsp;NUMC&nbsp;3 |  | `ANLB-NDPER` แถวเดียวกัน | [3](#ch-3) |
| 22 | dep_start | DateTime | AFABG,&nbsp;DATS&nbsp;8 | ติ๊ก | `ANLB-AFABG` แถวเดียวกัน | [3](#ch-3) |
| 23 | plan_date | DateTime | BDATU,&nbsp;DATS&nbsp;8 | ติ๊ก | วันที่ 31.12 ของปีใน key_date | [3](#ch-3) |
| 24 | plan_apc | Decimal&nbsp;13,2 | KANSW,&nbsp;CURR&nbsp;13,2 |  | `ANLC-KANSW` บวก `ANLC-ANSWL` ของ area 01 | [3](#ch-3) |
| 25 | plan_nbv | Decimal&nbsp;13,2 | KANSW,&nbsp;CURR&nbsp;13,2 |  | plan_apc ลบค่าเสื่อม 15 ช่องของ `ANLC` ในตารางของบทที่ 3 | [3](#ch-3) |
| 26 | currency | String&nbsp;5 | WAERS,&nbsp;CUKY&nbsp;5 |  | `T001-WAERS` | [3](#ch-3) |

### PostedValue 13 ช่อง

Structure คือ ZAMS_S_POSTED_VALUE ยอดทุกช่องรวมจาก `ACDOCA-HSL` ใน ledger 0L เลขบัญชีมาจาก `T095` กับ `T095B` [@ds-t095; @ds-t095b]

AMS เก็บลง `ams_sap_asset` เหมือนกัน แต่ไม่เก็บ fiscal_year, period, currency และ accum_depr ช่องหลังสุดใช้ตรวจว่ายอดในแถวเข้ากันเท่านั้น

| ที่ | ช่อง | Edm&nbsp;type | ใน `SE11` | Nullable | มาจาก | บทที่ |
|---:|---|---|---|---|---|---|
| 1 | **company_code** | String&nbsp;4 | BUKRS,&nbsp;CHAR&nbsp;4 |  | ค่าในคำถาม | [4](#ch-4) |
| 2 | **asset_no** | String&nbsp;12 | ANLN1,&nbsp;CHAR&nbsp;12 |  | `ACDOCA-ANLN1` | [4](#ch-4) |
| 3 | **sub_no** | String&nbsp;4 | ANLN2,&nbsp;CHAR&nbsp;4 |  | `ACDOCA-ANLN2` | [4](#ch-4) |
| 4 | **area** | String&nbsp;2 | AFABE_D,&nbsp;NUMC&nbsp;2 |  | ค่าในคำถาม | [4](#ch-4) |
| 5 | **fiscal_year** | String&nbsp;4 | GJAHR,&nbsp;NUMC&nbsp;4 |  | ค่าในคำถาม | [4](#ch-4) |
| 6 | **period** | String&nbsp;3 | POPER,&nbsp;NUMC&nbsp;3 |  | ค่าในคำถาม | [4](#ch-4) |
| 7 | value_date | DateTime | BUDAT,&nbsp;DATS&nbsp;8 | ติ๊ก | วันสุดท้ายของงวด ส่วนงวด 013 ถึง 016 ได้ 31.12 | [4](#ch-4) |
| 8 | currency | String&nbsp;5 | WAERS,&nbsp;CUKY&nbsp;5 |  | `ACDOCA-RHCUR` | [4](#ch-4) |
| 9 | asset_class | String&nbsp;8 | ANLKL,&nbsp;CHAR&nbsp;8 |  | `ANLA-ANLKL` | [4](#ch-4) |
| 10 | apc | Decimal&nbsp;23,2 | CURR&nbsp;23,2 |  | บัญชีใน `T095-KTANSW` งวด 000 ถึงงวดที่ถาม | [4](#ch-4) |
| 11 | accum_depr | Decimal&nbsp;23,2 | CURR&nbsp;23,2 |  | บัญชีใน `T095B-KTNAFB` กับ `T095B-KTSAFB` กลับเครื่องหมาย | [4](#ch-4) |
| 12 | nbv | Decimal&nbsp;23,2 | CURR&nbsp;23,2 |  | บัญชีของสองแถวข้างบน รวมกับบัญชีด้อยค่าใน `T095B-KTAAFB` | [4](#ch-4) |
| 13 | period_dep | Decimal&nbsp;23,2 | CURR&nbsp;23,2 |  | บัญชีชุดเดียวกับ nbv เฉพาะงวดที่ถาม และ `ACDOCA-SLALITTYPE` 07205 ถึง 07207 กลับเครื่องหมาย | [4](#ch-4) |

### Plant, Location และ CostCenter

Structure คือ ZAMS_S_PLANT, ZAMS_S_LOCATION และ ZAMS_S_COST_CENTER ทุกช่องอยู่ในบทที่ 8 [@ds-t001w; @ds-t001k; @ds-t499s; @ds-csks; @ds-cskt]

| Entity | ช่อง | Edm&nbsp;type | ใน `SE11` | Nullable | มาจาก |
|---|---|---|---|---|---|
| Plant | **plant** | String&nbsp;4 | WERKS_D,&nbsp;CHAR&nbsp;4 |  | `T001W-WERKS` |
| Plant | company_code | String&nbsp;4 | BUKRS,&nbsp;CHAR&nbsp;4 |  | `T001K-BUKRS` หาผ่าน `T001W-BWKEY` |
| Plant | name | String&nbsp;30 | NAME1,&nbsp;CHAR&nbsp;30 |  | `T001W-NAME1` |
| Location | **plant** | String&nbsp;4 | WERKS_D,&nbsp;CHAR&nbsp;4 |  | `T499S-WERKS` |
| Location | **location** | String&nbsp;10 | STORT,&nbsp;CHAR&nbsp;10 |  | `T499S-STAND` |
| Location | name | String&nbsp;40 | TEXT40,&nbsp;CHAR&nbsp;40 |  | `T499S-KTEXT` |
| CostCenter | **controlling_area** | String&nbsp;4 | KOKRS,&nbsp;CHAR&nbsp;4 |  | `CSKS-KOKRS` |
| CostCenter | **cost_center** | String&nbsp;10 | KOSTL,&nbsp;CHAR&nbsp;10 |  | `CSKS-KOSTL` |
| CostCenter | **valid_to** | DateTime | DATBI,&nbsp;DATS&nbsp;8 |  | `CSKS-DATBI` |
| CostCenter | valid_from | DateTime | DATAB,&nbsp;DATS&nbsp;8 | ติ๊ก | `CSKS-DATAB` |
| CostCenter | name | String&nbsp;20 | KTEXT,&nbsp;CHAR&nbsp;20 |  | `CSKT-KTEXT` ตามภาษาที่ถาม ถ้าไม่มีชื่อ ได้เลขของมันแทน |

### Change 18 ช่อง

Structure คือ ZAMS_S_CHANGE คอลัมน์ ใช้กับ บอกว่าช่องนั้นใช้กับ kind ไหน แก้ทะเบียนได้แค่เจ็ดช่อง คือช่องที่ 8 ถึง 14 ส่วนช่องที่ 16 ถึง 18 มีเฉพาะในคำตอบ

| ที่ | ช่อง | Edm&nbsp;type | ใน `SE11` | Nullable | ใช้กับ | ความหมาย หรือช่องใน SAP | บทที่ |
|---:|---|---|---|---|---|---|---|
| 1 | **message_id** | String&nbsp;20 | CHAR&nbsp;20 |  | ทุก&nbsp;kind | เลขรายการ SAP จำไว้ใน ZAMS_MESSAGE | [9](#ch-9) |
| 2 | kind | String&nbsp;5 | CHAR&nbsp;5 |  | ทุก&nbsp;kind | MOVE, TAG หรือ COUNT | [5](#ch-5) |
| 3 | company_code | String&nbsp;4 | BUKRS,&nbsp;CHAR&nbsp;4 |  | ทุก&nbsp;kind | เลือกทะเบียน | [5](#ch-5) |
| 4 | asset_no | String&nbsp;12 | ANLN1,&nbsp;CHAR&nbsp;12 |  | ทุก&nbsp;kind | เลือกทะเบียน | [5](#ch-5) |
| 5 | sub_no | String&nbsp;4 | ANLN2,&nbsp;CHAR&nbsp;4 |  | ทุก&nbsp;kind | เลือกทะเบียน | [5](#ch-5) |
| 6 | effective_on | DateTime | ADATU,&nbsp;DATS&nbsp;8 | ติ๊ก | ทุก&nbsp;kind | วันที่มีผล ของ MOVE คือวันแรกของช่วงใหม่ `ANLZ-ADATU` | [5](#ch-5) |
| 7 | fields | String&nbsp;80 | CHAR&nbsp;80 |  | ทุก&nbsp;kind | ชื่อช่องที่ตั้งใจแก้ คั่นด้วยจุลภาค เช่น location,room | [5](#ch-5) |
| 8 | location | String&nbsp;10 | STORT,&nbsp;CHAR&nbsp;10 |  | MOVE | `ANLZ-STORT` | [5](#ch-5) |
| 9 | room | String&nbsp;8 | RAUMNR,&nbsp;CHAR&nbsp;8 |  | MOVE | `ANLZ-RAUMN` | [5](#ch-5) |
| 10 | holder_no | String&nbsp;8 | PERNR_D,&nbsp;NUMC&nbsp;8 |  | MOVE | `ANLZ-PERNR` | [5](#ch-5) |
| 11 | tag_no | String&nbsp;25 | INVNR_ANLA,&nbsp;CHAR&nbsp;25 |  | TAG | `ANLA-INVNR` | [5](#ch-5) |
| 12 | serial_no | String&nbsp;18 | AM_SERNR,&nbsp;CHAR&nbsp;18 |  | TAG | `ANLA-SERNR` | [5](#ch-5) |
| 13 | counted_on | DateTime | IVDAT_ANLA,&nbsp;DATS&nbsp;8 | ติ๊ก | COUNT | `ANLA-IVDAT` | [5](#ch-5) |
| 14 | count_note | String&nbsp;15 | INVZU_ANLA,&nbsp;CHAR&nbsp;15 |  | COUNT | `ANLA-INVZU` | [5](#ch-5) |
| 15 | test_run | String&nbsp;1 | XFELD,&nbsp;CHAR&nbsp;1 |  | ทุก&nbsp;kind | X คือลองโดยไม่บันทึก | [5](#ch-5) |
| 16 | done | String&nbsp;1 | XFELD,&nbsp;CHAR&nbsp;1 |  | คำตอบ | X เมื่อบันทึกแล้วอ่านกลับได้ตรง ถ้าแค่ลองจะว่าง | [9](#ch-9) |
| 17 | written | String&nbsp;1 | XFELD,&nbsp;CHAR&nbsp;1 |  | คำตอบ | X เมื่อเขียนทะเบียนจริง ว่างเมื่อ SAP มีค่านี้อยู่แล้ว | [9](#ch-9) |
| 18 | changed_at | String&nbsp;19 | CHAR&nbsp;19 |  | คำตอบ | เวลาตามนาฬิกาของ SAP เช่น `2027-02-15T15:30:05` | [9](#ch-9) |

- **ห้ามว่าง** message_id, effective_on และ fields ขาดตัวเดียวก็ไม่ผ่าน
- **ช่องที่ไม่มีชื่อใน fields** ไม่ถูกแตะ แม้จะส่งค่ามาด้วย
- **ช่องที่มีชื่อใน fields แต่ไม่มีค่า** แปลว่าสั่งให้ว่าง เช่น เอาห้องออก

### สิ่งที่ต้องตั้งเพิ่มใน SE11 กับ SEGW

ช่องชนิด CURR ต้องบอกว่าสกุลเงินอยู่ช่องไหน [@abap-750-currency] กรอกในแท็บ Currency/Quantity Fields ส่วนวันที่ที่ว่างได้ต้องติ๊ก Nullable [@help-ea0437ca] เล่มนี้ติ๊กทุกช่องวันที่ที่ไม่ใช่ key

| Structure | ช่องที่ต้องบอกสกุลเงินใน `SE11` | Reference Table | Reference Field | ติ๊ก Nullable ใน `SEGW` |
|---|---|---|---|---|
| ZAMS_S_ASSET | plan_apc, plan_nbv | ZAMS_S_ASSET | CURRENCY | deactivation_date, first_acq_date, dep_start, plan_date |
| ZAMS_S_POSTED_VALUE | apc, accum_depr, nbv, period_dep | ZAMS_S_POSTED_VALUE | CURRENCY | value_date |
| ZAMS_S_COST_CENTER | ไม่มี | | | valid_from |
| ZAMS_S_CHANGE | ไม่มี | | | effective_on, counted_on |
| ZAMS_S_PLANT, ZAMS_S_LOCATION | ไม่มี | | | ไม่มี |

quantity ใน ZAMS_S_ASSET เป็น DEC ไม่ใช่ QUAN จึงไม่ต้องใส่ Reference Field

## Object ใน SAP ตามลำดับที่สร้าง

ทุกตัวอยู่ใน package ZAMS ยกเว้น role โค้ดอยู่ใน ams/abap/src ชื่อไฟล์คือชื่อ object เป็นตัวพิมพ์เล็ก ให้สร้างตามลำดับนี้ เพราะตัวหลังอ้างถึงตัวหน้า

| บทที่ | Object | สร้างใน | หมายเหตุ |
|---|---|---|---|
| [1](#ch-1) | ZCX_AMS_ASSET, ZCL_AMS_ASSET_READER | Eclipse หรือ `SE24` | รุ่นเล็กจาก app/abap/src อ่านได้ทีละใบ |
| [1](#ch-1) | ZAMS_S_ASSET | `SE11` | 13 ช่องแรก |
| [1](#ch-1) | Project ZAMS_ASSET_V1 | `SEGW` | ใส่โค้ดใน ZCL_ZAMS_ASSET_V1_DPC_EXT เฉพาะการถามแถวเดียว |
| [2](#ch-2) | Package ZAMS กับ transport request ใบแรก | `SE80` | แล้วย้ายของบทที่ 1 เข้ามา |
| [3](#ch-3) | ZCX_AMS_ASSET | Eclipse หรือ `SE24` | ทับด้วยรุ่นเต็ม มีเจ็ดสาเหตุ วางทั้งไฟล์ได้เฉพาะใน Eclipse (บทที่ 2) |
| [3](#ch-3) | ZCL_AMS_ASSET_RIGHT | `SE24` | ตรวจสิทธิ์ตาม asset class |
| [3](#ch-3) | ZCL_AMS_ASSET_READER | `SE24` | ทับด้วยรุ่นเต็ม อ่านทั้งบริษัทได้ |
| [4](#ch-4) | ZCL_AMS_POSTED_VALUES | `SE24` | รวมยอดที่ลงแล้ว |
| [4](#ch-4) | ZAMS_S_POSTED_VALUE | `SE11` | 13 ช่อง |
| [4](#ch-4) | Project ZAMS_VALUE_V1 | `SEGW` | สร้างไว้ก่อน ใส่โค้ดในบทที่ 7 |
| [5](#ch-5) | Message class ZAMS | `SE91` | ข้อความ 001 ถึง 008 |
| [5](#ch-5) | ZCX_AMS_CHANGE | Eclipse หรือ `SE24` | exception ที่พาเลขข้อความไปด้วย วิธีสร้างอยู่บทที่ 2 |
| [5](#ch-5) | ตาราง ZAMS_MESSAGE | `SE11` | จำเลขรายการที่ทำแล้ว วิธีสร้างอยู่บทที่ 9 |
| [5](#ch-5) | Function group ZAMS_MESSAGE กับ Z_AMS_MESSAGE_ADD | `SE80` | เป็น update function วิธีสร้างอยู่บทที่ 9 |
| [5](#ch-5) | ZIF_AMS_CHANGE_SAP | `SE24` | interface รวมสิ่งที่ต้องขอจาก SAP |
| [5](#ch-5) | ZCL_AMS_CHANGE_MESSAGE | `SE24` | แปลงรายการเป็นค่ากับธงของ BAPI |
| [5](#ch-5) | ZCL_AMS_CHANGE_SAP | `SE24` | ตัวเดียวที่เรียก `BAPI_FIXEDASSET_CHANGE` |
| [5](#ch-5) | ZCL_AMS_ASSET_CHANGE | `SE24` | ตรวจ เขียน แล้วอ่านกลับ |
| [6](#ch-6) | Unit test ของห้า class ในบทที่ 3 ถึง 5 | `SE24` | ไฟล์ที่ลงท้ายด้วย testclasses |
| [6](#ch-6) | Role ZAMS_INTERFACE | `PFCG` | สิทธิ์เรียกบริการเพิ่มในบทที่ 10 |
| [6](#ch-6) | Transport รอบแรก | `SE10` | ปล่อยแล้วใส่ของเพิ่มไม่ได้ บทที่ 7 จึงเปิดใบใหม่ |
| [7](#ch-7) | ZCL_AMS_FILTER, ZCL_AMS_HTTP_ERROR | `SE24` | ตัวแรกมี unit test |
| [7](#ch-7) | โค้ดของ ZCL_ZAMS_ASSET_V1_DPC_EXT กับ ZCL_ZAMS_VALUE_V1_DPC_EXT | `SE24` | ตัวแรกเพิ่มการถามเป็นชุด |
| [7](#ch-7) | ZAMS_S_ASSET กับ entity type Asset | `SE11`, `SEGW` | เพิ่มอีก 13 ช่อง |
| [8](#ch-8) | ZAMS_S_PLANT, ZAMS_S_LOCATION, ZAMS_S_COST_CENTER | `SE11` | 3, 3 และ 5 ช่อง |
| [8](#ch-8) | ZCL_AMS_CODES | `SE24` | อ่านรหัสทั้งตาราง |
| [8](#ch-8) | Project ZAMS_CODE_V1 | `SEGW` | ใส่โค้ดใน ZCL_ZAMS_CODE_V1_DPC_EXT |
| [9](#ch-9) | ZAMS_S_CHANGE | `SE11` | ชนิดเดียวกับ ty_change ใน ZCL_AMS_CHANGE_MESSAGE |
| [9](#ch-9) | Project ZAMS_CHANGE_V1 | `SEGW` | ใส่โค้ดใน ZCL_ZAMS_CHANGE_V1_DPC_EXT |
| [6](#ch-6) | Transport รอบที่สอง | `SE10` | ทำหลังบทที่ 9 ก่อนบทที่ 10 |

Generate ใน `SEGW` แล้ว บริการยังเรียกไม่ได้ ต้องเปิดใช้ใน `/IWFND/MAINT_SERVICE` ตัวละหนึ่งครั้ง คือ ZAMS_ASSET_V1 (บทที่ 1), ZAMS_VALUE_V1 (บทที่ 7), ZAMS_CODE_V1 (บทที่ 8) และ ZAMS_CHANGE_V1 (บทที่ 9)

ของใน ams/abap/sim เป็นตัวแสดงแทน SAP ห้ามสร้างในระบบจริง

## API ของ AMS

มี 69 เส้นทาง โค้ดอยู่ใน server/routes กติกาที่ใช้กับทุกเส้นทางมีสี่ข้อ

- **ล็อกอินแล้วได้ cookie** ชื่อ ams อยู่ได้ 10 ชั่วโมง
- **POST ทุกตัวต้องมี header** `x-ams: 1` และส่งเนื้อเป็น JSON การแนบไฟล์ส่งตัวไฟล์ไปเลย ไม่เกิน 12 MB
- **สำเร็จได้ 200** กับ JSON ชื่อช่องอยู่ใน shared/types ยกเว้นการเปิดไฟล์กับรูป QR ที่ได้ตัวไฟล์
- **ไม่สำเร็จได้** `{"error": "รหัส", "detail": ...}` ข้อความไทยอยู่ใน shared/messages.ts ยกเว้นสี่รหัสใน server/http.ts ซึ่งเกิดเมื่อโปรแกรมเรียกผิดเท่านั้น

| สถานะ | แปลว่า |
|---|---|
| 400 | ส่งมาผิดรูปแบบ อ่านค่าไม่ออก |
| 401 | ยังไม่ล็อกอิน ล็อกอินไม่ผ่าน หรือหมดเวลา |
| 403 | ไม่มีสิทธิ์ หรือไม่มี header `x-ams` |
| 404 | ไม่มีของที่ถาม หรือไม่มีเส้นทางนี้ |
| 409 | ตอนนี้ทำไม่ได้ เช่น มีคนทำไปก่อน |
| 413, 415 | ไฟล์ใหญ่เกิน หรือไม่ใช่ JPEG, PNG, PDF |
| 422 | กรอกไม่ครบ หรือค่าขัดกันเอง |
| 429 | ล็อกอินถี่เกินไป nginx เป็นคนตอบ (บทที่ 20) |
| 500 | AMS ผิดเอง ดูใน log |
| 502 | ต้องถาม SAP ก่อน แต่ SAP ไม่ตอบ หรือตอบมาว่าไม่ได้ |

ช่อง ใครเรียกได้ ใช้คำสั้นแทนคนกลุ่มเหล่านี้ (บทที่ 12) ส่วน ทุกคน หมายถึงทุกคนที่ล็อกอินแล้ว

- **คนที่เห็นของ** บัญชีสินทรัพย์, ผู้ดูแลระบบ AMS, ผู้ตรวจสอบ, ผู้ดูแลพื้นที่ของที่ตั้งนั้น, หัวหน้าแผนกของ cost center นั้น และคนที่ถือชิ้นนั้น
- **คนที่เห็นยอด** ชุดเดียวกัน แต่ตัดคนที่ถือกับผู้ดูแลระบบ AMS ออก
- **คนที่ดูรอบนับ** บัญชีสินทรัพย์, หัวหน้าแผนก, ผู้ดูแลพื้นที่ และผู้ตรวจสอบ
- **คนที่ดูเรื่อง SAP** ผู้ดูแลระบบ AMS, บัญชีสินทรัพย์ และผู้ตรวจสอบ

### ล็อกอิน ค้นหา และหน้าเครื่อง

| เส้นทาง | ทำอะไร | ใครเรียกได้ | บทที่ |
|---|---|---|---|
| `POST /api/login` | ล็อกอิน ส่ง userId กับ password | ใครก็ได้ | [12](#ch-12) |
| `POST /api/logout` | ออกจากระบบ | ทุกคน | [12](#ch-12) |
| `GET /api/me` | ฉันคือใคร มีบทบาทอะไรบ้าง | ทุกคน | [12](#ch-12) |
| `GET /api/todo` | การ์ดในหน้า งานของฉัน | ทุกคน ได้เฉพาะงานของตัวเอง | [11](#ch-11) |
| `GET /api/items` | ค้นหา รับ q, plant, location, room, status, holder, category, page หน้าละ 30 | ทุกคน ได้เฉพาะของที่ตัวเองเห็น | [12](#ch-12) |
| `GET /api/items/:id` | หน้าเครื่อง ช่อง may บอกว่าคนนี้กดอะไรได้ | ทุกคน แต่คนที่ไม่เห็นของได้แค่ชื่อ ที่ตั้ง และชื่อผู้ดูแล | [12](#ch-12) |
| `POST /api/items/:id` | แก้ name, category, serialNo, warrantyEnd แต่ละช่องส่งค่าเดิม (was) กับค่าใหม่ (now) | ผู้ดูแลพื้นที่ของชิ้นนั้น | [12](#ch-12) |
| `GET /api/items/:id/values` | แผนกับยอดที่ลงแล้ว | คนที่เห็นยอด | [12](#ch-12) |
| `GET /api/items/:id/history` | ประวัติทุกเรื่องของชิ้นนั้น | คนที่เห็นของ แต่ยอดเงินมีเฉพาะคนที่เห็นยอด | [12](#ch-12) |
| `GET /api/items/:id/files` | รายชื่อรูปและเอกสาร | คนที่เห็นของ แต่ใบกำกับภาษีเฉพาะคนที่เห็นยอด | [12](#ch-12) |
| `POST /api/items/:id/files` | แนบไฟล์ ใส่ kind, doc_no, doc_date ใน URL | คนที่ถือ, ผู้ดูแลพื้นที่, บัญชีสินทรัพย์ | [12](#ch-12) |
| `GET /api/files/:id` | เปิดไฟล์ | รูปทั้งเครื่อง ทุกคนเปิดได้ ไฟล์อื่น คนที่เห็นของ กับคนที่รับหรือพบของนั้น ใบกำกับภาษี เฉพาะคนที่เห็นยอด | [12](#ch-12) |
| `GET /api/tags/:tag` | หาของจากเลขป้าย | ทุกคน ได้แบบเดียวกับหน้าเครื่อง | [1](#ch-1),&nbsp;[15](#ch-15) |
| `GET /api/places` | โรงงาน ที่ตั้ง ห้อง และหมวด สำหรับช่องที่ให้เลือก | ทุกคน | [12](#ch-12) |

### คำขอ

| เส้นทาง | ทำอะไร | ใครเรียกได้ | บทที่ |
|---|---|---|---|
| `GET /api/request-items` | หาของที่จะขอ (q) พร้อมเหตุที่ขอไม่ได้ | ผู้ถือครอง, ผู้ดูแลพื้นที่ | [13](#ch-13) |
| `GET /api/people` | หาคนที่รับของได้ (q) | ผู้ถือครอง, ผู้ดูแลพื้นที่ | [13](#ch-13) |
| `GET /api/requests` | รายการคำขอ box คือ mine, approve, receive หรือ all | ทุกคน ได้ใบที่เกี่ยวกับตัวเอง คนที่ดูเรื่อง SAP ได้ทุกใบ | [13](#ch-13) |
| `GET /api/requests/:no` | คำขอหนึ่งใบ | คนที่เห็นใบนั้น | [13](#ch-13) |
| `POST /api/requests` | เปิดคำขอ ส่ง type, reason, itemIds, to, plannedOn | ผู้ดูแลพื้นที่ ส่วนผู้ถือครองขอได้แค่ส่งมอบของที่ตัวเองถือ | [13](#ch-13) |
| `POST /api/requests/:no/approve` | อนุมัติ | หัวหน้าแผนกที่ดูแล cost center ของทุกชิ้นในใบ และไม่ใช่คนขอ | [13](#ch-13) |
| `POST /api/requests/:no/reject` | ไม่อนุมัติ ส่ง reason | คนที่อนุมัติใบนั้นได้ | [13](#ch-13) |
| `POST /api/requests/:no/cancel` | ถอนคำขอ | คนขอ | [13](#ch-13) |
| `POST /api/requests/:no/confirm` | ยืนยันรับของ ส่ง movedOn กับ late | ผู้ถือครองคนใหม่ ถ้าไม่มีคนถือ คือผู้ดูแลพื้นที่ปลายทาง | [13](#ch-13) |
| `POST /api/requests/:no/post` | ใส่เลขเอกสารตัดออก ส่ง sapDocNo, fiscalYear, effectiveOn | บัญชีสินทรัพย์ที่ไม่ใช่คนขอหรือคนอนุมัติ | [18](#ch-18) |

### ป้าย

| เส้นทาง | ทำอะไร | ใครเรียกได้ | บทที่ |
|---|---|---|---|
| `GET /api/labels` | รายการเลขป้าย รับ q กับ state คือ free, printed หรือ all | ผู้ดูแลพื้นที่, บัญชีสินทรัพย์ | [14](#ch-14) |
| `POST /api/labels/reserve` | จองเลข ส่ง group, count, reservedFor ครั้งละไม่เกิน 200 | ผู้ดูแลพื้นที่, บัญชีสินทรัพย์ | [14](#ch-14) |
| `POST /api/labels/print` | จดว่าพิมพ์ ส่ง tags กับ reason ใบแทนส่งได้ครั้งละหนึ่งเลข พร้อม serialNo หรือ witness | ผู้ดูแลพื้นที่ | [14](#ch-14) |
| `POST /api/labels/:tag/close` | ปิดเลข ส่ง reason | บัญชีสินทรัพย์ หรือผู้ดูแลพื้นที่ที่จองเลขหรือดูแลของชิ้นนั้น | [14](#ch-14) |
| `GET /api/labels/:tag/qr` | รูป QR เป็น SVG | ทุกคน | [14](#ch-14) |

### ตรวจนับ จอของคนนับ

| เส้นทาง | ทำอะไร | ใครเรียกได้ | บทที่ |
|---|---|---|---|
| `GET /api/count` | พื้นที่ที่ฉันต้องนับ กับของที่ฉันถือแต่ยังหาไม่เจอ | ทุกคน | [16](#ch-16) |
| `GET /api/rounds/:no/list` | รายการที่ล็อกไว้ทั้งรอบ | คนนับของรอบ ช่วงตามของรวมผู้ดูแลพื้นที่ด้วย | [17](#ch-17) |
| `POST /api/rounds/:no/lines` | ส่งผลนับใน lines ครั้งละไม่เกิน 200 แถว ได้คำตอบทีละแถว | คนนับของพื้นที่ ช่วงตามของเพิ่มผู้ดูแลพื้นที่ กับคนนับทุกคนของรอบ | [16](#ch-16),&nbsp;[17](#ch-17) |
| `POST /api/rounds/:no/phone` | โทรศัพท์บอกว่ายังค้างกี่แถว ส่ง phoneId, location, waiting, done | คนนับของพื้นที่ คนอื่นเรียกได้แต่ไม่ถูกจด | [17](#ch-17) |
| `POST /api/rounds/:no/areas/:location/finish` | จบพื้นที่ ส่ง phoneId | บัญชีสินทรัพย์ หรือคนนับของพื้นที่ | [16](#ch-16) |
| `POST /api/lines/:line/files` | แนบรูปหรือเอกสารกับแถวนับ ใส่ kind กับ key ใน URL | ขึ้นกับ kind ดูตารางสุดท้ายของ A.4 | [17](#ch-17),&nbsp;[18](#ch-18) |

### ตรวจนับ หน้าสรุปรอบนับ

| เส้นทาง | ทำอะไร | ใครเรียกได้ | บทที่ |
|---|---|---|---|
| `GET /api/rounds/setup` | ตัวเลือกในฟอร์มเปิดรอบ รับ plant | บัญชีสินทรัพย์ | [16](#ch-16) |
| `GET /api/rounds` | รอบทั้งหมด | คนที่ดูรอบนับ | [16](#ch-16) |
| `POST /api/rounds` | เปิดรอบ หรือแก้รอบที่ยังไม่เริ่ม ส่ง plant, areas และ roundNo เมื่อแก้ | บัญชีสินทรัพย์ | [16](#ch-16) |
| `GET /api/rounds/:no` | สรุปรอบ เรื่องที่ต้องตาม และเหตุที่ยังปิดไม่ได้ | คนที่ดูรอบนับ | [18](#ch-18) |
| `GET /api/rounds/:no/lines` | ของทุกชิ้น กับทุกแถวที่นับ | คนที่ดูรอบนับ แต่หัวหน้าแผนกกับผู้ดูแลพื้นที่ได้แค่พื้นที่ของตัวเอง | [18](#ch-18) |
| `GET /api/rounds/:no/sap` | วันที่นับของทุกเลข SAP และส่งถึงไหนแล้ว | เหมือนแถวบน | [18](#ch-18) |
| `POST /api/rounds/:no/start` | ล็อกรายการ แล้วเริ่มนับ | บัญชีสินทรัพย์ | [16](#ch-16) |
| `POST /api/rounds/:no/delete` | ลบรอบที่ยังไม่เริ่ม | บัญชีสินทรัพย์ | [16](#ch-16) |
| `POST /api/rounds/:no/areas/:location/counters` | เปลี่ยนคนนับ ส่ง counters ทำได้จนกว่าพื้นที่นั้นจะจบ | บัญชีสินทรัพย์ | [16](#ch-16) |
| `POST /api/rounds/:no/areas/:location/sign` | เซ็นรับผลของพื้นที่ | หัวหน้าแผนกที่มีของในพื้นที่นั้นมากที่สุด | [18](#ch-18) |
| `POST /api/rounds/:no/close` | ปิดรอบ ถ้ายังมีโทรศัพท์ค้างส่ง ต้องใส่ withoutPhones | บัญชีสินทรัพย์ | [18](#ch-18) |
| `POST /api/lines/:line/notes` | จดว่าตามของไปถึงไหน ส่ง note | บัญชีสินทรัพย์ หรือผู้ดูแลพื้นที่ที่เกี่ยวกับแถวนั้น | [18](#ch-18) |

### อ่านจาก SAP

| เส้นทาง | ทำอะไร | ใครเรียกได้ | บทที่ |
|---|---|---|---|
| `GET /api/sync` | รอบอ่านล่าสุด กับงานที่ค้างเกินเวลา ใส่ single=1 ได้การอ่านทีละใบ | คนที่ดูเรื่อง SAP | [3](#ch-3),&nbsp;[19](#ch-19) |
| `POST /api/sync` | สั่งอ่านทั้งบริษัท ส่ง what เป็น codes คืออ่านรหัส missingIsTrue คือรายชื่อที่ยืนยันแล้วว่าหายจริง | ผู้ดูแลระบบ AMS | [3](#ch-3),&nbsp;[8](#ch-8) |
| `POST /api/items/:id/refresh` | อ่านใบเดียวใหม่ | คนที่เห็นของ | [1](#ch-1),&nbsp;[3](#ch-3) |
| `GET /api/events` | สิ่งที่เปลี่ยนใน SAP รับ from, to, kind, page | คนที่ดูเรื่อง SAP แต่ผู้ดูแลระบบ AMS ไม่เห็นยอด | [3](#ch-3) |
| `GET /api/codes` | โรงงาน ที่ตั้ง และ cost center พร้อมสถานะ | ผู้ตรวจสอบ, ผู้ดูแลระบบ AMS | [8](#ch-8) |
| `POST /api/codes/open` | เปิดใช้รหัสใหม่ ส่ง plant (ที่ตั้งเติม location) หรือ controllingArea กับ costCenter | ผู้ดูแลระบบ AMS | [8](#ch-8) |
| `GET /api/rooms` | ห้องทั้งหมด | ผู้ตรวจสอบ, ผู้ดูแลระบบ AMS | [8](#ch-8) |
| `POST /api/rooms` | เพิ่มห้อง ส่ง plant, location, room ถ้าชื่อคล้ายห้องที่มีอยู่ ต้องใส่ sure | ผู้ดูแลระบบ AMS | [8](#ch-8) |
| `GET /api/periods` | งวดที่ยืนยันแล้ว กับงวดถัดไป | บัญชีสินทรัพย์, ผู้ตรวจสอบ | [4](#ch-4) |
| `POST /api/periods` | ยืนยันงวดแล้วอ่านยอด ส่ง company, year, period, amounts ถ้าไม่ส่ง amounts คืออ่านใหม่อย่างเดียว | บัญชีสินทรัพย์ | [4](#ch-4) |
| `POST /api/periods/publish` | เผยแพร่ยอดของงวด ส่ง company, year, period | บัญชีสินทรัพย์ | [4](#ch-4) |

### ส่งเข้า SAP และข้อมูลที่ไม่ตรงกัน

| เส้นทาง | ทำอะไร | ใครเรียกได้ | บทที่ |
|---|---|---|---|
| `GET /api/outbox` | รายการส่ง SAP รับ status, from, to, page หน้าละ 50 | คนที่ดูเรื่อง SAP | [19](#ch-19) |
| `GET /api/outbox/:id` | รายการเดียว | คนที่ดูเรื่อง SAP | [19](#ch-19) |
| `GET /api/outbox/:id/sap` | ถาม SAP ว่าตอนนี้มีค่าอะไร | คนที่ดูเรื่อง SAP | [19](#ch-19) |
| `POST /api/outbox/:id/retry` | ส่งซ้ำ ถ้าใส่ effectiveOn หรือ newNumber จะได้รายการใหม่แทน | ผู้ดูแลระบบ AMS | [19](#ch-19) |
| `POST /api/outbox/:id/cancel` | ยกเลิกรายการ ส่ง reason | ผู้ดูแลระบบ AMS | [19](#ch-19) |
| `GET /api/freezes` | ช่วงงดส่ง | คนที่ดูเรื่อง SAP | [19](#ch-19) |
| `POST /api/freezes` | เริ่มงดส่ง ส่ง reason กับ startsAt | ผู้ดูแลระบบ AMS | [19](#ch-19) |
| `POST /api/freezes/:id/release` | ปลดงดส่ง ถ้าปิดปีเสร็จแล้ว ส่ง closedYear | ผู้ดูแลระบบ AMS | [19](#ch-19) |
| `GET /api/conflicts` | ข้อมูลที่ไม่ตรงกับ SAP | คนที่ดูรอบนับ ได้เฉพาะของที่ตัวเองเห็น | [19](#ch-19) |
| `POST /api/conflicts/:id/see` | จดว่าเห็นอะไรที่หน้าเครื่อง ส่ง place, tag หรือ serialNo | ผู้ดูแลพื้นที่ที่ AMS หรือ SAP บอกว่าของอยู่ | [19](#ch-19) |
| `POST /api/conflicts/:id/decide` | ตัดสินว่าฝั่งไหนถูก ส่ง decision | คนเดียวกับแถวบน แต่เรื่องผู้ถือครองเป็นของหัวหน้าแผนก | [19](#ch-19) |

### คำที่ต้องส่งให้ตรงทุกตัว

บางช่องรับเฉพาะคำในตารางนี้ ส่งคำอื่นแล้วไม่ผ่าน ยกเว้นตัวกรองในสามแถวสุดท้าย ถ้าสะกดผิดจะไม่มีคำเตือน แค่ได้แถวไม่ตรงกับที่ขอ

| เรื่อง | ช่อง | ใส่ได้ |
|---|---|---|
| เปิดคำขอ | type | ย้ายที่, ส่งมอบ, ตัดออก |
| เปิดคำขอตัดออก | reason | ขึ้นต้นด้วย ขาย, ทำลาย หรือ หาย ถ้ามีรายละเอียดต่อ ให้เว้นวรรคก่อน |
| จองเลขป้าย | group | MC, IT, FN, VH, BD |
| พิมพ์ป้าย | reason | ใบแรก, ไหม้, หลุด |
| แนบไฟล์กับของ | kind | รูปทั้งเครื่อง, รูปป้ายเก่า, รูปป้าย, รูปจากการไปดูของ, ใบรับมอบ, ใบกำกับภาษี, เล่มทะเบียนรถ, ใบรับซาก |
| แนบไฟล์กับแถวนับ | kind | รูปจากการนับ (ส่งได้เฉพาะคนที่นับแถวนั้น), รูปจากผู้ถือครอง (คนที่ถือของที่หาไม่เจอ), เอกสารยืนยัน, หลักฐานคืนเจ้าของ (สองคำหลังคือคนที่เขียน notes ของแถวนั้นได้) |
| ส่งผลนับ | method, condition | method คือ สแกน, รูป หรือ เอกสาร ส่วน condition คือ ใช้งานอยู่, ไม่ได้ใช้, ชำรุด หรือ null |
| งดส่ง | reason | รันค่าเสื่อม, ยกยอด, ปิดปี, user ที่ใช้เชื่อมมีปัญหา, SAP หยุดหรือย้ายโปรแกรม, ช่วงเปิดใช้ AMS |
| ข้อมูลที่ไม่ตรงกัน | place, decision | place คือ AMS หรือ SAP ส่วน decision คือ AMS ถูก หรือ SAP ถูก |
| ค้นหาของ | status | ยังไม่ส่งมอบ, พร้อมใช้, ส่งซ่อม, ให้ยืม, หาไม่เจอ, รอตัดออก, ตัดออกแล้ว หรือ ยังไม่ตัดออก ซึ่งหมายถึงทุกสถานะที่ไม่ใช่ ตัดออกแล้ว |
| รายการส่ง SAP | status | รอส่ง, ส่งแล้ว, SAP ไม่รับ, ยกเลิก หรือ late คือรอส่งเกินหนึ่งชั่วโมง ทั้งที่ควรส่งไปแล้ว |
| สิ่งที่เปลี่ยนใน SAP | kind | ทะเบียนใหม่, มีมูลค่า, ราคาทุนเปลี่ยน, กลับรายการซื้อ, จำนวนเปลี่ยน, ตัดออก, กลับรายการตัดออก, cost center เปลี่ยน, ที่ตั้งเปลี่ยน, ผู้ถือครองเปลี่ยน, หาไม่เจอใน SAP, ข้อมูลอื่นเปลี่ยน |

## ตัวแปรที่ตั้งได้

ทุกตัวเป็น environment variable แก้แล้วต้องเปิดโปรแกรมใหม่ บนเครื่องจริงใส่ในไฟล์ที่คัดลอกจาก ops/ams.env.example กับ ops/backup.env.example (บทที่ 20)

### ของ AMS

| ตัวแปร | ใช้ทำอะไร | ถ้าไม่ตั้ง | บนเครื่องจริง | บทที่ |
|---|---|---|---|---|
| DATABASE_URL | ที่อยู่ของ PostgreSQL | AMS ใช้ PGlite ในตัว ส่วน `migrate` หยุดพร้อมบอกว่าไม่ได้ตั้ง | ต้องตั้ง AMS เข้าด้วย ams_web ส่วน `migrate` เข้าด้วย ams_owner | [2](#ch-2),&nbsp;[20](#ch-20) |
| AMS_DATA | โฟลเดอร์ของ PGlite | ข้อมูลอยู่ในหน่วยความจำ ปิดแล้วหาย | ไม่มีผล เพราะใช้ PostgreSQL | [2](#ch-2),&nbsp;[19](#ch-19) |
| AMS_FILES | โฟลเดอร์รูปกับเอกสาร | ams/files | ต้องตั้ง | [20](#ch-20) |
| AMS_JOBS | 1 คืออ่านและส่ง SAP เองตามเวลา | ไม่อ่านและไม่ส่งเอง | 1 และเปิดโปรแกรมได้ชุดเดียว | [19](#ch-19),&nbsp;[20](#ch-20) |
| AMS_HTTPS | 1 คือส่ง cookie ทาง https เท่านั้น | ส่งทาง http ด้วย | 1 | [12](#ch-12),&nbsp;[15](#ch-15) |
| AMS_TAG_URL | ที่อยู่ในลิงก์ของ QR | `https://tag.example.com/` | ต้องตั้งก่อนพิมพ์ป้ายใบแรก | [14](#ch-14) |
| HOST | รับคำขอทางที่อยู่ไหน | 127.0.0.1 เปิดได้จากเครื่องเดียวกันเท่านั้น | 127.0.0.1 เพราะ nginx อยู่หน้า | [11](#ch-11),&nbsp;[20](#ch-20) |
| PORT | port ของ AMS | 8080 | ให้ตรงกับใน ops/nginx.conf | [20](#ch-20) |
| AMS_DIST | โฟลเดอร์หน้าจอที่ build แล้ว | ams/dist | ไม่ต้องตั้ง | |
| AMS_SCENE | ชื่อฉากของบริษัทตัวอย่าง | `npm start` ไม่ใส่ข้อมูลให้ `npm run demo` ใช้ golive | **ห้ามตั้ง** | [2](#ch-2) |
| AMS_NOW | ให้ AMS คิดว่าตอนนี้คือเวลานี้ | ใช้นาฬิกาของเครื่อง | **ห้ามตั้ง** | [10](#ch-10),&nbsp;[19](#ch-19),&nbsp;[20](#ch-20) |

ถ้าตั้ง AMS_SCENE ไว้ แต่ SAP_URL ชี้ไปเครื่องอื่น AMS จะไม่ยอมเปิด วันของแต่ละฉากอยู่ในหัวข้อ เรื่องในเล่มเกิดวันไหน ตอนต้นเล่ม

### ต่อกับ SAP

AMS กับ `check-sap` อ่านชุดนี้เหมือนกัน

| ตัวแปร | ใช้ทำอะไร | ถ้าไม่ตั้ง | บนเครื่องจริง | บทที่ |
|---|---|---|---|---|
| SAP_URL | ที่อยู่ของ SAP Gateway | `http://localhost:8000` | ต้องตั้ง | [10](#ch-10) |
| SAP_CLIENT | เลข client | ไม่ส่งเลข client ไปกับคำขอ | ต้องตั้ง | [6](#ch-6),&nbsp;[10](#ch-10) |
| SAP_CERT, SAP_KEY | ไฟล์ใบรับรองกับกุญแจ | ใช้รหัสผ่านแทน ถ้าตั้งตัวเดียว AMS ไม่ถาม SAP เลย | ต้องตั้งทั้งคู่ | [10](#ch-10) |
| SAP_USER | user ที่เข้าด้วยรหัสผ่าน | AMSRFC01 | ไม่ใช้ เมื่อมีใบรับรอง | [10](#ch-10) |
| SAP_PASSWORD | รหัสผ่าน | demo ถ้า SAP_URL เป็นเครื่องนี้ ถ้าเป็นเครื่องอื่น AMS ไม่ถาม SAP เลย | ไม่ใช้ เมื่อมีใบรับรอง | [10](#ch-10) |
| NODE_EXTRA_CA_CERTS | ใบรับรองของผู้ออกที่บริษัทตั้งเอง Node.js เป็นคนอ่าน [@node-cli] | Node.js เชื่อเฉพาะผู้ออกที่มันรู้จัก | ตั้งเมื่อ SAP ใช้ใบรับรองของบริษัท | [10](#ch-10),&nbsp;[20](#ch-20) |

### สำรองและกู้

ops/backup.sh กับ ops/restore.sh ต้องมี DATABASE_URL กับ AMS_FILES ด้วย ไม่อย่างนั้นหยุดเอง คราวนี้ DATABASE_URL เข้าด้วย ams_owner

| ตัวแปร | ใช้ทำอะไร | ถ้าไม่ตั้ง | บนเครื่องจริง | บทที่ |
|---|---|---|---|---|
| BACKUPS | โฟลเดอร์ที่เก็บชุดสำรอง | ops/backup.sh หยุดเอง | ต้องตั้ง | [20](#ch-20) |
| PGPASSFILE | ไฟล์รหัสผ่าน โปรแกรมของ PostgreSQL เป็นคนอ่าน [@gh-pg-libpq] | หาไฟล์ .pgpass ในโฟลเดอร์ home ของ user | ต้องตั้ง เพราะไม่ใส่รหัสใน DATABASE_URL | [20](#ch-20) |

### SAP จำลองกับชุดทดสอบ

ทั้งตารางนี้ห้ามมีบนเครื่องจริง ระวังสามตัวที่ชื่อเหมือนของ AMS คือ HOST, SAP_USER และ SAP_PASSWORD ถ้าเปิดสองโปรแกรมในหน้าต่างเดียวกัน จะได้ค่าเดียวกันทั้งคู่

| ตัวแปร | ใครอ่าน | ใช้ทำอะไร | ถ้าไม่ตั้ง | บทที่ |
|---|---|---|---|---|
| SAP_PORT | SAP จำลอง | port | 8000 | [2](#ch-2) |
| HOST | SAP จำลอง | รับคำขอทางที่อยู่ไหน | 127.0.0.1 | |
| SAP_USER, SAP_PASSWORD | SAP จำลอง | user กับรหัสผ่านที่ยอมให้เข้า | AMSRFC01 กับ demo | |
| SAP_DAY | SAP จำลอง | วันที่เริ่ม | 2027-01-11 | [20](#ch-20) |
| SAP_DAY | `abap:test` | ข้อมูลมีถึงวันไหน | 2028-01-31 | |
| SAP_PAGE | SAP จำลอง | หน้าละกี่แถว | 10 | [7](#ch-7) |
| SAP_ZEROS | SAP จำลอง | 1 คือส่งเลขแบบมีศูนย์นำหน้า | ตัดศูนย์ทิ้ง | [2](#ch-2),&nbsp;[20](#ch-20) |
| SAP_DOWN | SAP จำลอง | 1 คือเปิดมาแล้วไม่ตอบใคร | ตอบตามปกติ | |
| SAP_CA, SAP_TLS_KEY, SAP_TLS_CERT | SAP จำลอง | สามไฟล์สำหรับลอง https กับใบรับรอง ต้องครบทั้งสาม | http ธรรมดา | [10](#ch-10) |
| ABAP_OUTPUT | SAP จำลอง | โฟลเดอร์ของ ABAP ที่แปลงแล้ว | abap/output | |
| TEST_DATABASE_URL | `npm test` | ทดสอบกับ PostgreSQL จริง ชุดทดสอบล้างฐานข้อมูลนี้ทุกครั้ง | ใช้ PGlite และข้ามข้อที่ต้องมี PostgreSQL | [2](#ch-2),&nbsp;[13](#ch-13),&nbsp;[14](#ch-14) |
| ONLY | ชุดทดสอบหน้าจอใน e2e | รันเฉพาะข้อที่ชื่อมีคำนี้ | รันทุกข้อ | [14](#ch-14),&nbsp;[15](#ch-15),&nbsp;[17](#ch-17) |
| SHOTS | ชุดทดสอบหน้าจอใน e2e | โฟลเดอร์ที่เก็บภาพจอ | ไม่เก็บ | |
| VERBOSE | ชุดทดสอบหน้าจอใน e2e | แสดง error ของโปรแกรมที่มันเปิด | ไม่แสดง | |

ระหว่างที่ SAP จำลองเปิดอยู่ ใช้ปุ่ม /sim เปลี่ยนวัน ถอนสิทธิ์ หรือทำให้ไม่ตอบได้โดยไม่ต้องเปิดใหม่ (บทที่ 2)

## ค่าของไทยแคบิเนตที่ต้องเปลี่ยน

ค่าเหล่านี้เขียนไว้ในโค้ด ถ้าใช้กับบริษัทอื่น ให้แก้ให้ครบก่อนใส่ของชุดแรก ที่อยู่ไฟล์นับจากโฟลเดอร์ ams

1. รัน `npm test` ให้ผ่านครบก่อนแก้ เพราะชุดทดสอบกับฉากใน story ใช้ค่าของไทยแคบิเนต แก้แล้วบางข้อจะไม่ผ่านจนกว่าจะแก้ test กับ story ตาม
2. ไล่แก้ตามตารางข้างล่าง ค่าที่อยู่ใน ABAP ต้องแก้ในระบบพัฒนาแล้วย้ายขึ้นไป (บทที่ 6)
3. สั่ง `npm run build` ใหม่ เพราะหลายค่าอยู่ในหน้าจอ

ส่วน company code, area หลัก, ปีล่าสุดที่ปิดแล้ว และวันตัดยอด ไม่ได้อยู่ในโค้ด แต่เป็นช่อง company_code, main_area, last_closed_year และ started_on ของตาราง `ams_company` (บทที่ 10)

### ป้าย ต้องแก้ก่อนพิมพ์ใบแรก

| ค่า | แก้ที่ | ถ้าลืม |
|---|---|---|
| อักษร TC ในแบบของเลขป้าย | `shared/tag.ts` ตัวแปร TAG | สแกนป้ายของคุณแล้วขึ้นว่า QR นี้ไม่ใช่ป้ายของบริษัท |
| อักษร TC ตอนออกเลข | `server/labels.ts` สองที่ใน reserveTags | เลขที่จองได้ยังขึ้นต้นด้วย TC |
| อักษร TC ในฐานข้อมูล | เงื่อนไข ams_tag_tag_no_check ของ `ams_tag` | จองเลขไม่ได้ ขึ้นว่า ระบบมีปัญหา |
| อักษร TC-BD ของอาคาร | `shared/count.ts` ฟังก์ชัน isBuilding | อาคารไปอยู่ในรายการที่ต้องเดินนับ |
| อักษร TC ในตัวอย่างบนจอ | `shared/messages.ts` ข้อความ bad_number กับช่องพิมพ์เลขใน `WrongItem.tsx`, `ScanPage.tsx` และ `TagField.tsx` | จอยกตัวอย่างเป็นเลขของบริษัทอื่น |
| กลุ่ม MC, IT, FN, VH, BD | `shared/types/labels.ts` ตัวแปร TAG_GROUPS กับ `shared/messages.ts` ข้อความ label_group | ไม่มีกลุ่มของคุณให้เลือก |
| ตัวนับเลขของแต่ละกลุ่ม | sequence ชื่อ ams_tag_ ต่อด้วยชื่อกลุ่มตัวพิมพ์เล็ก | จองเลขกลุ่มนั้นไม่ได้ ขึ้นว่า ระบบมีปัญหา |
| เลขแรกของกลุ่ม คือ BD 2, MC 15, VH 6, IT 18, FN 151 | sequence ตัวเดียวกัน ตั้งใหม่ด้วย setval (บทที่ 20) | เลขแรกที่จองไม่ต่อจากป้ายที่คุณมีอยู่ |
| ตัวนับเลขหลังกู้ฐานข้อมูล | `ops/after-restore.sql` กลุ่มละหนึ่งบรรทัด | กู้แล้วเลขที่พิมพ์ไปแล้วอาจออกซ้ำ |
| ป้าย 50 x 25 มม. และ QR 20.5 มม. ซึ่งพอกับโดเมนไม่เกิน 17 ตัว | `web/pages/labels/sheet.css` | ป้ายไม่พอดีกระดาษ หรือจุดของ QR เล็กจนกล้องอ่านยาก (บทที่ 14) |

ของที่อยู่ในฐานข้อมูล คือเงื่อนไขของ `ams_tag` กับ sequence ห้ามแก้ในไฟล์เดิม เพราะ `migrate` ไม่รันไฟล์เก่าซ้ำ ให้เขียนสคริปต์ใหม่ในโฟลเดอร์ db ใช้เลขถัดไป ตัวอย่างนี้ของบริษัทที่ใช้อักษร AB และเพิ่มกลุ่ม TL

```sql
-- db/019_our_labels.sql
alter table ams_tag drop constraint ams_tag_tag_no_check;
alter table ams_tag add constraint ams_tag_tag_no_check
  check (tag_no ~ '^AB-[A-Z]{2}-[0-9]{4}$');
create sequence ams_tag_tl maxvalue 9999;
```

ชื่อกลุ่มต้องเป็นอักษรอังกฤษสองตัว และเลขมีสี่หลัก หลัง `migrate` ให้รัน ops/roles.sql ด้วย ไม่อย่างนั้น AMS ไม่มีสิทธิ์ใช้ sequence ใหม่

### ค่าที่มาจากการตั้งค่าของ SAP

| ค่า | แก้ที่ | ถ้าลืม |
|---|---|---|
| Asset class ของงานระหว่างก่อสร้าง 4000 | `shared/sap.ts` ตัวแปร UNDER_CONSTRUCTION | ของที่ยังสร้างไม่เสร็จถูกส่งที่ตั้งเข้า SAP ถ้าคุณมี class 4000 ที่ใช้อย่างอื่น AMS จะไม่ส่งและไม่เทียบให้เลย |
| ชื่อของ asset class | `web/pages/sync/words.ts` ตัวแปร CLASS | หน้า อ่านมูลค่าจาก SAP มีแต่เลข class หรือได้ชื่อผิด |
| Class ที่ให้อ่านและแก้ | role ZAMS_INTERFACE (บทที่ 6) | ขาดสิทธิ์อ่านแม้ class เดียว อ่านทั้งบริษัทไม่ได้ (403) ขาดสิทธิ์แก้ คิวหยุดทั้งคิว |
| Ledger 0L | ค่า leading_ledger ใน ZCL_AMS_POSTED_VALUES | ยอดที่ลงแล้วว่าง หรือมาจากสมุดอื่น (บทที่ 4) |
| Area 01 ของแผนสิ้นปี | ค่า book_area ใน ZCL_AMS_ASSET_READER | ได้แผนของ area 01 แต่ AMS เก็บในชื่อ area หลักของคุณ โดยไม่มีอะไรเตือน |
| Area 01 ใน `check-sap` | `server/sap/check.ts` ข้อ posted values | ลองยอดผิด area |
| ชื่อ area คือ 01 บัญชี และ 15 ภาษี | `web/pages/items/ValueTab.tsx` ตัวแปร AREA | แท็บมูลค่ามีแต่เลข area หรือได้ชื่อผิด |
| คำว่า บาท | `ListPage.tsx`, `ValueTab.tsx` และ `history.ts` ใน web/pages/items กับ `DetailPage.tsx` ใน web/pages/requests | ทุกยอดขึ้นว่าบาท ทั้งที่บัญชีใช้สกุลอื่น |
| ภาษาที่ถาม SAP คือ en | `server/sap/client.ts` บรรทัด accept-language | cost center ที่ไม่มีชื่ออังกฤษขึ้นเป็นเลข (บทที่ 8) |
| ชื่อ user AMSRFC01 ในข้อความ | `shared/sap-messages.ts` กับ `web/pages/sync/words.ts` | จอบอกให้ไปตรวจ user ผิดชื่อ ส่วน user ที่ใช้เข้า SAP จริงตั้งด้วย SAP_USER หรือใบรับรอง |
| บริษัท 1000 กับสินทรัพย์ 200012-0 ใน `check-sap` | ไม่ต้องแก้ ใส่ company code เลขสินทรัพย์ และวันเองทุกครั้ง | ไปถามใบของไทยแคบิเนต แล้วขึ้น FAIL |

### ชื่อ เวลา และค่าที่จอเลือกให้ก่อน

| ค่า | แก้ที่ | ถ้าลืม |
|---|---|---|
| ชื่อบริษัท | `web/Login.tsx`, `web/public/manifest.webmanifest`, `web/pages/labels/Sheet.tsx` และ `ops/ams.service` | หน้าล็อกอิน ชื่อแอปบนโทรศัพท์ และป้ายทุกใบเป็นชื่อบริษัทอื่น |
| ชื่อเว็บ ams.example.com กับ tag.example.com | `ops/nginx.conf` สี่บรรทัด | สแกนป้ายด้วยแอปกล้องแล้วไปผิดเว็บ หรือขึ้นเตือนเรื่องใบรับรอง |
| โรงงาน 1000 ในฟอร์มเปิดรอบนับ | `web/pages/count/RoundForm.tsx` กับ `server/routes/count.ts` | ช่องโรงงานว่าง และไม่มีพื้นที่ให้ติ๊กจนกว่าจะเลือกโรงงานเอง |
| รอบอ่านเช้า 05:00 | `server/jobs/scheduler.ts` กับข้อความใน `SyncPage.tsx` และ `CodesPage.tsx` | ถ้า SAP ปิดเวลานั้น รอบแรกล้ม แล้ว AMS ลองใหม่ทุกชั่วโมง |
| บัญชีปิดงวดในห้าวันทำการ จันทร์ถึงศุกร์ | `server/jobs/remind.ts` | คำเตือนว่ายังไม่ได้ยืนยันงวดขึ้นเร็วหรือช้าไป |
| ให้เวลาตามของ 4 วันหลังนับจบ | `server/count-follow.ts` ตัวแปร DAYS | วันครบกำหนดในหน้า สรุปรอบนับ ไม่ตรงกับที่บริษัทตกลง |
| เวลาไทย | ค้น Asia/Bangkok กับ +07:00 ใน server, web และ ops | ถ้าอยู่ประเทศอื่น วันที่อาจผิดไปหนึ่งวัน |

### เมื่อปีบัญชีไม่ใช่ปีปฏิทิน

โค้ดทั้งสองฝั่งถือว่าปีบัญชีคือมกราคมถึงธันวาคม ถ้าของคุณไม่ใช่ ต้องแก้ทุกแถวก่อนอ่านทะเบียนจริงครั้งแรก วิธีคิดอยู่บทที่ 3 กับ 4

| แก้ที่ | จุดไหน | ถ้าลืม |
|---|---|---|
| ZCL_AMS_ASSET_READER | lv_year ใน select_rows, plan_date กับเงื่อนไขปีใน to_asset | แผนสิ้นปีมาผิดปี หรือได้ No plan values for this fiscal year |
| ZCL_AMS_POSTED_VALUES | last_day | value_date ผิดเดือน |
| `server/sap/index.ts` | values ตรวจว่า value_date อยู่ในเดือนของงวด | อ่านงวดไม่สำเร็จ ขึ้นว่า SAP answered another question |
| `server/jobs/period.ts` | lastDay, following และ nextPeriod | งวดที่รอยืนยันผิดเดือน |
| `server/item-values.ts` | PUBLISHED | ยอดที่ยังไม่เผยแพร่หลุดขึ้นจอ |
| `server/sap/check.ts` | ข้อ posted values | `check-sap` ถามผิดงวด |
| `web/pages/requests/PostForm.tsx` | fiscalYear | เลขเอกสารตัดออกถูกจดไว้คู่กับปีผิด |
| `server/jobs/sender.ts` | จุดที่เทียบปีของวันที่มีผลกับ last_closed_year | รายการของปีที่ปิดแล้วถูกส่ง หรือปีที่ยังเปิดถูกกันไว้ |
| `server/outbox-steps.ts` | checkDay | เลือกวันของปีที่ปิดแล้วได้ หรือเลือกวันของปีที่ยังเปิดไม่ได้ |
| `server/outbox-view.ts` | openFrom | จอบอกวันแรกที่เลือกได้ผิด |
| `server/freezes.ts` | thisYear | AMS ให้จดว่าปิดปีได้เร็วหรือช้ากว่าที่ปีจบจริง |
