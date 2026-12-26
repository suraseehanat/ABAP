# ตารางและช่องที่ AMS ใช้

หน้านี้ไว้เปิดคู่กับโปรแกรม ตอนเขียนตัวอ่าน (ดึงข้อมูลจาก SAP) ตัวส่ง (เขียนกลับเข้า SAP) หรือสร้างฐานข้อมูลของ AMS แล้วอยากรู้ว่าช่องหนึ่งมาจากไหน ยาวเท่าไร และว่างได้ไหม เลขในวงเล็บท้ายข้อความคือบทที่บอกเหตุผล

ถ้ามีชื่อช่องของ SAP ในมือ เริ่มที่หัวข้อช่องที่อ่านจาก SAP ถ้าหาตารางของ AMS ให้ดูหัวข้อภาพรวมว่าอยู่กลุ่มไหน ถ้าเจอค่าที่อ่านไม่ออก เช่น 99991231 ให้ไปหัวข้อค่าที่ต้องแปลความ

## ชนิดข้อมูลของสองระบบ

หน้านี้เขียนตาม S/4HANA Finance 1605 ชนิดกับความยาวฝั่ง SAP มาจาก ABAP Dictionary ระดับ ECC [@ds-anla; @ds-anlz; @ds-anlb] ซึ่งตารางทะเบียนใน 1605 ยังเป็นชุดเดิม [@help-cefbe154] ให้ทีม ABAP เทียบกับระบบของคุณก่อนสร้างตาราง ฝั่ง AMS ใช้ชนิดของ PostgreSQL

| ใน SAP | คืออะไร | เก็บใน AMS เป็น |
|---|---|---|
| CHAR 12 | ข้อความยาวไม่เกิน 12 ตัว | varchar ยาวเท่ากัน |
| CHAR 12 เติมศูนย์ | ข้อความ แต่ถ้าเป็นตัวเลขล้วน SAP เติมศูนย์ข้างหน้าจนเต็มช่อง ใน ABAP Dictionary คือช่องที่ Conversion Routine เป็น ALPHA [@ds-doma-anln1] | varchar เก็บศูนย์ไว้ครบ ตัดเฉพาะตอนแสดง |
| NUMC 8 | ตัวเลขล้วนที่เก็บเป็นข้อความ มีศูนย์นำเสมอ | varchar ถ้าเป็นรหัส และ smallint ถ้าเป็นจำนวนปีหรืองวด |
| DATS 8 | วันที่แบบ 20270215 ปี ค.ศ. | date |
| QUAN 13,3 | จำนวน 13 หลัก เป็นทศนิยม 3 หลัก | numeric(13,3) |
| DEC 23,4 | ยอดเงินที่ BAPI ส่ง ทศนิยมสี่ตำแหน่ง [@ds-bapi1022_values] | numeric(23,2) ห้ามใช้ float |

ที่ตั้ง ห้อง เลขป้าย serial number และหมายเหตุการนับ เป็นช่องข้อความที่ AMS ส่งเข้า SAP ทั้งห้าช่องไม่ได้เปิดให้เก็บตัวพิมพ์เล็ก [@ds-doma-ap_stand; @ds-doma-char8; @ds-doma-invnr_anla; @ds-doma-gernr; @ds-doma-invzu_anla] จึงให้แปลงเป็นตัวพิมพ์ใหญ่ก่อนส่งและก่อนเทียบเสมอ

## ช่องที่อ่านจาก SAP

### ทะเบียนกับแผน ด้วย GETLIST

ตารางนี้คือสิ่งที่ได้จาก `BAPI_FIXEDASSET_GETLIST` (21) ชื่อก่อนเครื่องหมาย / คือตารางที่ BAPI คืนมา ซึ่งต้องใส่ X ใน REQUESTEDTABLESX ก่อน [@ds-getlist] อีกสามพารามิเตอร์ที่ต้องส่งทุกครั้งคือ COMPANYCODE CHAR 4, EVALUATIONDATE DATS 8 และ DEPRECIATIONAREA NUMC 2

ทุกแถวที่คืนมาบอกแค่เลขหลักกับเลขย่อย ตัวเชื่อมจึงต้องเติม company_code จากค่าที่ส่งไปถามเอง ถ้าทีม ABAP ทำบริการ OData ให้แทน ตกลงกันให้คืนชื่อช่องของ AMS ตามตารางนี้

| ช่องใน SAP | ชื่อบนจอ | ชนิด | BAPI คืนมาใน | เก็บที่ `ams_sap_asset` | ระวัง |
|---|---|---|---|---|---|
| `ANLA-BUKRS` | Company Code | CHAR 4 | ไม่คืน เป็นพารามิเตอร์ COMPANYCODE | company_code | ถามได้ครั้งละหนึ่งบริษัท |
| `ANLA-ANLN1` | Asset | CHAR 12 เติมศูนย์ | ทุกตาราง / ASSET | asset_no | 200012 คือ 000000200012 (2) |
| `ANLA-ANLN2` | Subnumber | CHAR 4 เติมศูนย์ | ทุกตาราง / SUBNUMBER | sub_no | 0 คือ 0000 ห้ามเก็บเป็นค่าว่าง |
| `ANLA-ANLKL` | Class | CHAR 8 เติมศูนย์ | GENERALDATA / ASSETCLASS | asset_class | 2000 คือ 00002000 |
| `ANLA-TXT50` | Description | CHAR 50 | GENERALDATA / DESCRIPT | description | ชื่อทางบัญชี ไม่ใช่ชื่อใน `ams_item` (20) |
| `ANLA-MENGE` | Quantity | QUAN 13,3 | GENERALDATA / QUANTITY | quantity | หน่วยอยู่ใน BASE_UOM (`ANLA-MEINS`) ดูว่าเป็นชิ้นก่อนเทียบกับจำนวนของ (23) |
| `ANLA-INVNR` | Inventory number | CHAR 25 | GENERALDATA / INVENT_NO | tag_no | เลขเดียวอยู่ได้หลายทะเบียน (18) |
| `ANLA-SERNR` | Serial number | CHAR 18 เติมศูนย์ | GENERALDATA / SERIAL_NO | serial_no | เลขล้วนต้องตัดศูนย์นำก่อนเทียบ (20) |
| `ANLA-ZUGDT` | First acquisition on | DATS 8 | POSTINGINFORMATION / INITIAL_ACQ | first_acq_date | อาจค้างอยู่หลังกลับรายการซื้อ ให้ดู apc ด้วย (2) |
| `ANLA-DEAKT` | Deactivation on | DATS 8 | POSTINGINFORMATION / DEACT_DATE | deactivation_date | ตัดออกบางส่วนแล้วยังว่าง (14) |
| `ANLZ-ADATU` `ANLZ-BDATU` | Valid from, Valid to | DATS 8 | TIMEDEPENDENTDATA / FROM_DATE, TO_DATE | ไม่เก็บ | ใช้เลือกแถวที่คลุมวันนี้ ก่อนหยิบห้าช่องถัดไป |
| `ANLZ-KOSTL` | Cost Center | CHAR 10 เติมศูนย์ | TIMEDEPENDENTDATA / COSTCENTER | cost_center | 1010 คือ 0000001010 (3) |
| `ANLZ-WERKS` | Plant | CHAR 4 | TIMEDEPENDENTDATA / PLANT | plant | ไม่เติมศูนย์ |
| `ANLZ-STORT` | Location | CHAR 10 | TIMEDEPENDENTDATA / LOCATION | location | มีความหมายเมื่ออยู่คู่กับ plant (3) |
| `ANLZ-RAUMN` | Room | CHAR 8 | TIMEDEPENDENTDATA / ROOM | room | SAP ไม่มีรายการให้ตรวจ W02 กับ W-02 จึงเป็นคนละห้อง (7) |
| `ANLZ-PERNR` | Personnel Number | NUMC 8 | TIMEDEPENDENTDATA / PERSON_NO | holder_no | ศูนย์แปดตัวคือไม่มีผู้ถือครอง |
| `ANLB-AFABE` | Depreciation area | NUMC 2 | DEPRECIATIONAREAVALS / AREA | area | เก็บเป็นข้อความ "01" ขอได้ครั้งละชุด (4) |
| `ANLB-XAFBE` | Deact | CHAR 1 | DEPRECIATIONAREAS / DEACTIVATE | ไม่เก็บ | เป็น X คือปิด area นั้น อย่าสร้างแถว (4) |
| `ANLB-AFASL` | DKey | CHAR 4 | DEPRECIATIONAREAS / DEP_KEY | dep_key | สี่ช่องนี้มีได้หลายช่วงวันที่ เลือกช่วงที่คลุมวันนี้ (8) |
| `ANLB-NDJAR` | UseLife | NUMC 3 | DEPRECIATIONAREAS / ULIFE_YRS | life_years | 005 คือ 5 ปี |
| `ANLB-NDPER` | Prd | NUMC 3 | DEPRECIATIONAREAS / ULIFE_PRDS | life_periods | เศษของปี นับเป็นงวด |
| `ANLB-AFABG` | ODep Start | DATS 8 | DEPRECIATIONAREAS / ODEP_START_DATE | dep_start | ไม่ใช่วันที่พร้อมใช้เสมอไป (9) |
| คำนวณให้ | - | NUMC 4 | DEPRECIATIONAREAVALS / FISC_YEAR | value_date | แปลงเป็นวันสิ้นปีบัญชี เช่น 31.12.2027 |
| คำนวณให้ | Acquisition value | DEC 23,4 | DEPRECIATIONAREAVALS / CURRENT_APC | apc | ยอด ณ สิ้นปีบัญชี ไม่ใช่วันนี้ [@ds-bapi1022_values] สกุลเงินอยู่ช่อง CURRENCY |
| คำนวณให้ | Net book value | DEC 23,4 | DEPRECIATIONAREAVALS / CURRENT_NBV | nbv | เป็นแผน จึงใส่ value_type เป็น plan (21) |

เรื่องต่อไปนี้ขอจาก BAPI ตัวเดียวกันได้ แต่ไม่เก็บลง `ams_sap_asset`

| ช่องใน SAP | ชื่อบนจอ | ชนิด | BAPI คืนมาใน | ใช้ทำอะไร |
|---|---|---|---|---|
| `ANLA-AIBN1` `ANLA-AIBN2` | Original asset | CHAR 12 กับ 4 เติมศูนย์ | ORIGIN / ORIG_ASSET, ORIG_ASSET_SUBNO | หาเลขเดิมของทะเบียนที่รับโอนมา (13) อาจเป็นเลขของระบบเก่า (23) |
| `ANLA-INKEN` | Include asset in inventory list | CHAR 1 | INVENTORY / INCLUDE_IN_LIST | เตือนบัญชีก่อนรอบนับว่าทะเบียนไหนลืมติ๊ก (19) |
| `ANLA-IVDAT` `ANLA-INVZU` | Last inventory on, Inventory note | DATS 8 กับ CHAR 15 | INVENTORY / DATE, NOTE | เปิดดูตอนเตรียมรอบนับ ไม่เทียบหาความขัดแย้ง (20) |
| `ANLA-HERST` `ANLA-TYPBZ` `ANLA-LAND1` | Manufacturer, Type name, Country of origin | CHAR 30, 15 และ 3 | ORIGIN / MANUFACTURER, TYPE_NAME, COUNTRY | เพิ่มช่องในสำเนาเมื่อมีจอที่ใช้ (20) |

### เรื่องที่ GETLIST ไม่ให้

| อยากรู้ | ต้นทางใน SAP | ได้มาทางไหน | เก็บที่ |
|---|---|---|---|
| ทะเบียนกรอกครบไหม | `ANLA-ANEQS` NUMC 1 | บริการของทีม ABAP (21) | `ams_sap_asset` completeness |
| ยอดที่ลงแล้วถึงงวด | `ACDOCA` ส่วน area ที่ไม่ลง G/L อยู่ `FAAT_DOC_IT` | บริการของทีม ABAP หลังบัญชียืนยันงวด (15, 21) ดูช่องที่ใช้ในหัวข้อถัดไป | `ams_sap_asset` แถว posted ช่อง apc, nbv, period_dep |
| รายการเอกสารของเครื่อง | เอกสารบัญชี | บริการของทีม ABAP อ่านสดตอนเปิดจอ (12, 21) | ไม่เก็บ |
| ใครแก้ช่องไหนใน SAP | `CDHDR-USERNAME` `CDHDR-UDATE` `CDPOS-FNAME` | คนเปิด `S_ALR_87012037` หรือบริการของทีม ABAP (7, 21) | ไม่เก็บ |
| รหัส plant ชื่อ และบริษัทที่ใช้ | `T001W-WERKS` CHAR 4 `T001W-NAME1` CHAR 30 แล้วไป `T001K-BUKRS` CHAR 4 ผ่าน `T001W-BWKEY` | บริการอ่านรหัส ทุกเช้า (3) | `ams_ref_plant` |
| รหัสที่ตั้งกับชื่อ | `T499S-WERKS` CHAR 4 `T499S-STAND` CHAR 10 `T499S-KTEXT` CHAR 40 | บริการอ่านรหัส ทุกเช้า (3) | `ams_ref_location` |
| Cost center กับช่วงที่ใช้ได้ | `CSKS-KOKRS` CHAR 4 `CSKS-KOSTL` CHAR 10 เติมศูนย์ `CSKS-DATAB` `CSKS-DATBI` DATS 8 ชื่ออยู่ `CSKT-KTEXT` CHAR 20 | บริการอ่านรหัส ทุกเช้า (3) | `ams_ref_cost_center` |
| เลขเอกสารที่ลงตามคำขอ | `BKPF-BUKRS` CHAR 4 `BKPF-GJAHR` NUMC 4 `BKPF-BELNR` CHAR 10 เติมศูนย์ | บัญชีสินทรัพย์พิมพ์ (14) | `ams_request` company_code, fiscal_year, sap_doc_no |
| เลขที่ใบกำกับภาษี | `BKPF-XBLNR` CHAR 16 | คนแนบไฟล์พิมพ์จากกระดาษ (9) | `ams_file` doc_no |
| Invoice มาแล้วหรือยัง | `EKKN-ANLN1` `EKKN-ANLN2` แล้วไป `EKBE-VGABE` `EKBE-SHKZG` `EKBE-MENGE` | บริการของทีม ABAP รุ่นแรกตัดออกได้ (10) | ไม่เก็บ |
| Equipment ผูกกับเลขสินทรัพย์ไหน | `ILOA-ANLNR` CHAR 12 `ILOA-ANLUN` CHAR 4 ต่อกับ `EQUI-EQUNR` CHAR 18 ผ่าน `EQUZ-ILOAN` ของช่วงที่คลุมวันนี้ (`EQUZ-DATAB` `EQUZ-DATBI`) | บริการของทีม ABAP เฉพาะบริษัทที่ใช้ PM (20) | เลข equipment อยู่ `ams_equi_link` |

### ยอดที่ลงแล้ว จาก ACDOCA

AMS ไม่ได้อ่าน `ACDOCA` เอง บริการของทีม ABAP รวมยอดแล้วคืนเป็นชื่อช่องของ AMS (21) ใช้ตารางนี้ตกลงกันว่าช่องไหนใช้กรอง ช่องไหนใช้รวม ชื่อช่องมาจากเอกสารของ SAP [@help-642c8a53; @sup-3361382699; @help-4f0ffc57] ส่วนชนิดกับความยาวให้ดูใน `SE11`

| ช่องใน SAP | คืออะไร | บริการใช้อย่างไร | เก็บที่ `ams_sap_asset` |
|---|---|---|---|
| `ACDOCA-RLDNR` | Ledger | กรองตัวเดียว ในตัวอย่างคือ 0L | ไม่เก็บ |
| `ACDOCA-RBUKRS` | Company code | กรองหนึ่งบริษัท | company_code |
| `ACDOCA-GJAHR` `ACDOCA-POPER` | ปีบัญชีกับงวด | ปีเดียว งวด 000 ถึงงวดที่ขอ | value_date เป็นวันสิ้นงวดที่ขอ |
| `ACDOCA-AFABE` | Depreciation area | กรอง 01 | area |
| `ACDOCA-ANLN1` `ACDOCA-ANLN2` | เลขหลักกับเลขย่อย | หนึ่งแถวต่อทะเบียน ข้ามบรรทัดที่ไม่มีเลข | asset_no, sub_no |
| `ACDOCA-RACCT` | เลขบัญชี G/L | กรองเฉพาะบัญชีราคาทุน ค่าเสื่อมสะสม และค่าเผื่อด้อยค่า รายชื่ออยู่ใน `T095-KTANSW` `T095B-KTNAFB` `T095B-KTSAFB` และ `T095B-KTAAFB` | ไม่เก็บ |
| `ACDOCA-HSL` | ยอดในสกุลเงินของบริษัท | รวมเฉพาะบัญชีราคาทุนได้ apc รวมทุกบัญชีที่กรองไว้ได้ nbv | apc, nbv |
| `ACDOCA-RHCUR` | สกุลเงินของ HSL | ส่งมาในคำตอบ | ไม่เก็บ เว้นแต่มีหลายสกุลเงิน |
| `ACDOCA-SLALITTYPE` | ชนิดของบรรทัด | รวม 07205, 07206 และ 07207 ของงวดเดียว ในบัญชีชุดเดียวกับข้างบน แล้วกลับเครื่องหมาย | period_dep |

ทุกแถวใส่ value_type เป็น posted ส่วน area 15 ไม่มีใน `ACDOCA` ถ้าต้องใช้ยอดที่ลงแล้วระหว่างปี ให้ทีม ABAP อ่านจาก `ANLC` ตามสูตรในภาคผนวก A

## ช่องที่ AMS ส่งเข้า SAP

ส่งด้วย `BAPI_FIXEDASSET_CHANGE` ผ่านฟังก์ชันครอบของทีม ABAP (22) ได้เจ็ดช่อง กับวันเริ่มของช่วงอีกหนึ่ง

ทุกช่องที่แก้ต้องใส่ X ที่ช่องชื่อเดียวกันในโครงสร้างคู่ คือ TIMEDEPENDENTDATAX, GENERALDATAX และ INVENTORYX [@ds-bapi-change; @ds-feglg003x; @ds-feglg001x; @ds-feglg011x]

| ช่องใน SAP | ใส่ค่าใน | ค่ามาจาก | ส่งเมื่อ |
|---|---|---|---|
| `ANLA-BUKRS` `ANLA-ANLN1` `ANLA-ANLN2` | COMPANYCODE, ASSET, SUBNUMBER | `ams_outbox` company_code, asset_no, sub_no | ทุกครั้ง ใช้บอกว่าแก้ทะเบียนใบไหน สามช่องนี้ไม่มี X |
| `ANLZ-ADATU` DATS 8 | TIMEDEPENDENTDATA / FROM_DATE | `ams_outbox` effective_on | ทุกครั้งที่ส่งสามช่องถัดไป |
| `ANLZ-STORT` CHAR 10 | TIMEDEPENDENTDATA / LOCATION | `ams_move` to_location | ปลายทางยืนยันรับแล้ว และอยู่ plant เดิม (7) |
| `ANLZ-RAUMN` CHAR 8 | TIMEDEPENDENTDATA / ROOM | `ams_move` to_room | พร้อมที่ตั้งเสมอ ที่ตั้งใหม่ไม่มีห้องก็ส่งค่าว่างพร้อม X (22) |
| `ANLZ-PERNR` NUMC 8 | TIMEDEPENDENTDATA / PERSON_NO | `ams_move` to_holder | ผู้รับยืนยันแล้ว และรหัสพนักงานเป็นชุดเดียวกัน (7) |
| `ANLA-INVNR` CHAR 25 | GENERALDATA / INVENT_NO | `ams_item` tag_no | ช่องใน SAP ยังว่าง หรือตัดสินแล้วว่า AMS ถูก (18, 20) |
| `ANLA-SERNR` CHAR 18 | GENERALDATA / SERIAL_NO | `ams_item` serial_no | อ่านจากแผ่นป้ายผู้ผลิตแล้ว ยาวเกิน 18 ตัวไม่ส่ง (20) |
| `ANLA-IVDAT` DATS 8 | INVENTORY / DATE | `ams_count_line` counted_at แถวล่าสุดที่เห็นของ ไม่ใช้แถวที่ยืนยันด้วยเอกสาร | หลังปิดรอบนับ หนึ่งข้อความต่อหนึ่งเลข (19) |
| `ANLA-INVZU` CHAR 15 | INVENTORY / NOTE | `ams_count_round` round_no | พร้อมวันที่นับ (19) |

ชนิดกับความยาวของช่องใน BAPI ตรงกับช่องในตารางทุกแถว [@ds-feglg003; @ds-feglg001; @ds-feglg011] ถ้าหลายชิ้นใช้เลขเดียวกัน เช่น เก้าอี้ 500003-0 หรือเลขนั้นเป็นงานระหว่างก่อสร้าง ส่งได้แค่สองแถวสุดท้าย ส่วนของชิ้นเดียวที่มีหลายเลขย่อย ต้องส่งให้ครบทุกเลข (5, 20)

### คำตอบที่ได้กลับมา

| ช่องใน RETURN | ชนิด [@ds-bapiret2] | เก็บที่ `ams_outbox` |
|---|---|---|
| TYPE | CHAR 1 | ไม่เก็บ ใช้ตัดสิน status |
| ID | CHAR 20 | sap_msg_id |
| NUMBER | NUMC 3 | sap_msg_no เก็บเป็นข้อความ เพราะ 003 กับ 3 ไม่เหมือนกัน |
| MESSAGE | CHAR 220 | last_error |

::: note ถ้าบริษัทใช้ PM
ที่ตั้ง ห้อง และ serial number ส่งไปที่ equipment ได้อีกสามช่องผ่าน `BAPI_EQUI_CHANGE` ช่อง MAINTLOC, MAINTROOM และ MANSERNO [@ds-bapi_equi_change; @ds-bapi_itob] ซึ่งเก็บที่ `ILOA-STORT` CHAR 10, `ILOA-MSGRP` CHAR 8 และ `EQUI-SERGE` CHAR 30 เป็นคนละรายการกับของทะเบียนสินทรัพย์ (20, 22)
:::

## ช่องที่ AMS ห้ามส่ง

`BAPI_FIXEDASSET_CHANGE` มีที่ให้ใส่ค่าของช่องเหล่านี้ครบทุกช่อง [@ds-bapi-change] ฟังก์ชันครอบจึงต้องอนุญาตเป็นรายช่อง แล้วปฏิเสธที่เหลือก่อนถึง BAPI

| ช่องใน BAPI | ช่องใน SAP | ถ้าส่งไป | ทำแทนอย่างไร |
|---|---|---|---|
| TIMEDEPENDENTDATA / SHUTDOWN | `ANLZ-XSTIL` CHAR 1 | ค่าเสื่อมหยุดและอายุยืดออก ถ้า depreciation key ยอม [@help-6d3dde53] | ส่งซ่อมเป็นสถานะใน AMS เท่านั้น (8) |
| TIMEDEPENDENTDATA / SHIFT_FACT | `ANLZ-MSFAK` DEC 3,2 | ค่าเสื่อมส่วนที่ผันแปรตามกะถูกคูณด้วยค่านี้ ถ้า area นั้นตั้งส่วนนี้ไว้ [@help-6d3dde53] | ให้บัญชีแก้ใน `AS02` (8) |
| DEPRECIATIONAREAS ทั้งตาราง | `ANLB-AFASL` `ANLB-NDJAR` `ANLB-NDPER` `ANLB-AFABG` และช่องอื่นของ `ANLB` | แผนค่าเสื่อมเปลี่ยน | ให้บัญชีแก้หลังมีผู้อนุมัติ (8) |
| TIMEDEPENDENTDATA / COSTCENTER | `ANLZ-KOSTL` CHAR 10 | อาจเกิดเอกสารโอนเอง ขึ้นกับการตั้งค่า [@help-2606ae51] | คำขอ เปลี่ยน cost center (13) |
| TIMEDEPENDENTDATA / BUS_AREA, PROFIT_CTR, SEGMENT | `ANLZ-GSBER` CHAR 4 `ANLZ-PRCTR` `ANLZ-SEGMENT` CHAR 10 | เหมือนแถว cost center และบางบริษัทตั้งให้ profit center กับ segment เปลี่ยนได้ผ่านแผนปรับองค์กร (reorganization plan) เท่านั้น [@help-94f13167] | คำขอ เปลี่ยน cost center (13) |
| TIMEDEPENDENTDATA / PLANT | `ANLZ-WERKS` CHAR 4 | ที่ตั้งเดิมไม่มีใน plant ใหม่ และ cost center ยังเป็นของเดิม | คำขอ เปลี่ยน cost center แล้วบัญชีแก้ plant ที่ตั้ง และห้องคราวเดียว การย้ายแบบนี้ AMS จึงไม่ส่งที่ตั้งกับห้องด้วย (13) |
| INVENTORY / INCLUDE_IN_LIST | `ANLA-INKEN` CHAR 1 | ค่าว่างพร้อม X อาจล้างเครื่องหมาย แล้วของหายจากรายการตรวจนับของ SAP | ไม่ใส่ X ที่ช่องนี้ (19) |
| GENERALDATA / ASSETCLASS | `ANLA-ANLKL` CHAR 8 | เปลี่ยน class ทำได้ทางเดียว คือโอนไปทะเบียนใบใหม่ [@help-2606ae51] | แจ้งบัญชี (13) |
| GENERALDATA / DESCRIPT, QUANTITY และ POSTINGINFORMATION | `ANLA-TXT50` `ANLA-MENGE` `ANLA-AKTIV` `ANLA-DEAKT` | เขียนทับช่องที่ SAP เป็นเจ้าของ | แจ้งบัญชี (20) |

นอกจากนี้ BAPI ยังรับอีกหลายกลุ่ม เช่น ALLOCATIONS, ORIGIN, LEASING และ EXTENSIONIN ซึ่ง AMS ไม่ได้ใช้ ให้ปฏิเสธทั้งกลุ่ม

## ตารางของ AMS: ภาพรวม

ภาพความสัมพันธ์อยู่บทที่ 24 รุ่นคือรุ่นแรกของ AMS ที่ต้องมีตารางนั้น

| กลุ่ม | ตาราง | รุ่น |
|---|---|---|
| ของจริงและป้าย | `ams_item` `ams_sap_link` `ams_move` `ams_file` `ams_tag` `ams_tag_print` | 1 |
| คำขอ | `ams_request` `ams_request_item` | 1 |
| สำเนาจาก SAP | `ams_sap_asset` `ams_sap_event` `ams_sync_log` `ams_ref_plant` `ams_ref_location` `ams_ref_cost_center` | 1 |
| | `ams_period` | 2 |
| ส่งและตรวจกับ SAP | `ams_outbox` `ams_recon_line` | 1 |
| | `ams_freeze` `ams_conflict` | 2 |
| | `ams_equi_link` เฉพาะบริษัทที่ใช้ PM | 3 |
| ตรวจนับ | `ams_count_round` `ams_count_area` `ams_count_expected` `ams_count_line` | 2 |
| สิทธิ์และค่าตั้ง | `ams_user_role` `ams_audit` `ams_company` `ams_room` | 1 |

ทุกตารางใช้กติกาเดียวกัน

- **null** เขียนว่า ได้ เฉพาะช่องที่ว่างได้ ช่องที่ไม่ได้เขียนต้องมีค่าเสมอ
- **ลูกศร →** คือ foreign key ไปตารางนั้น เลขสินทรัพย์ในทุกตารางไม่ได้ผูกกับ `ams_sap_asset` เพราะที่นั่นเลขเดียวมีหลายแถว
- **ท้ายชื่อช่อง** ลงท้ายด้วย _on คือวันที่ _at คือเวลาพร้อมเขตเวลา และ _by คือชื่อผู้ใช้จากระบบล็อกอิน
- **ใครเปลี่ยน status เมื่อไร** ไม่มีช่องในตารางนั้นเอง ให้ดูจาก `ams_audit` เช่น เวลาที่ล็อกรายการของรอบนับ หรือคนที่ยกเลิกรายการส่ง (24)
- **ห้ามแก้และห้ามลบแถว** ใน `ams_move`, `ams_count_line` และ `ams_audit` ส่วนตารางอื่นแก้ได้ แต่ให้ปิดแถวแทนการลบ (1, 24)

## ของจริงและป้าย

### ams_item หนึ่งแถวต่อของจริงหนึ่งชิ้น

| ช่อง | ชนิด | key | null | ความหมาย |
|---|---|---|---|---|
| item_id | varchar(12) | PK | | เลขประจำชิ้นที่ AMS ออก เช่น M-000012 ไม่เปลี่ยนตลอดอายุ (5) |
| parent_item_id | varchar(12) | → `ams_item` | ได้ | ตัวแม่ที่ชิ้นนี้ติดอยู่ เช่น แขนกลชี้ไปที่เครื่องเชื่อม (5) |
| tag_no | varchar(25) | ไม่ซ้ำ → `ams_tag` | ได้ | เลขป้าย ว่างได้เฉพาะของที่ยังไม่ติดป้าย (18) |
| name | varchar(100) | | | ชื่อที่หน้างานเรียก |
| category | varchar(40) | | ได้ | ประเภทเครื่องที่ AMS ใช้ค้น ไม่ใช่ asset class (5) |
| serial_no | varchar(30) | | ได้ | เลขจากแผ่นป้ายผู้ผลิต ยาวกว่าช่องใน SAP ได้ (20) |
| status | varchar(20) | | | สถานะของชิ้น (24) |
| plant | varchar(4) | → `ams_ref_plant` | | Plant ปัจจุบัน |
| location | varchar(10) | → `ams_ref_location` | ได้ | ที่ตั้งปัจจุบัน ผูกเป็นคู่กับ plant ว่างได้เฉพาะอาคาร (6) |
| room | varchar(8) | → `ams_room` | ได้ | ห้องปัจจุบัน ผูกพร้อม plant กับที่ตั้ง (3) |
| holder_no | varchar(8) | | ได้ | รหัสพนักงานผู้ถือครอง ว่างได้ถ้าใช้กันทั้งแผนก (7) |
| received_on | date | | ได้ | วันที่ได้มา ว่างได้เฉพาะของเก่าที่ไม่มีหลักฐานเหลือ (9) |
| ready_on | date | | ได้ | วันที่พร้อมใช้ ว่างจนกว่าจะส่งมอบ (9) |
| warranty_end | date | | ได้ | วันหมดประกันของชิ้นนี้ (6) |
| tax_kind | varchar(60) | | ได้ | ประเภททางภาษี บัญชีสินทรัพย์เป็นคนเลือก (9) |
| loaned_to | varchar(60) | | ได้ | แผนกหรือคนที่ยืม ต้องมีเมื่อสถานะเป็น ให้ยืม (7) |
| due_back_on | date | | ได้ | วันที่ต้องคืน ต้องมีคู่กับ loaned_to |
| lessor | varchar(60) | | ได้ | ผู้ให้เช่า เฉพาะของเช่า (1) |
| lease_end | date | | ได้ | วันครบสัญญาเช่า |
| no_sap_reason | varchar(20) | | ได้ | เหตุที่ยังไม่มีเลข SAP ว่างเมื่อผูกเลขแล้ว (1, 23) |

### ams_sap_link ชิ้นนี้ใช้เลข SAP ไหน ในช่วงไหน

ไม่มี PK แต่ฐานข้อมูลต้องกันชิ้นเดิมผูกเลขเดิมในช่วงวันที่ที่ทับกัน คำสั่งสร้างอยู่บทที่ 5

| ช่อง | ชนิด | key | null | ความหมาย |
|---|---|---|---|---|
| item_id | varchar(12) | → `ams_item` | | ชิ้น |
| company_code | varchar(4) | | | เลขสินทรัพย์ซ้ำกันข้ามบริษัทได้ จึงต้องเก็บทุกครั้ง (13) |
| asset_no | varchar(12) | | | เลขหลักแบบเต็ม 12 ตัว หลายชิ้นใช้เลขเดียวกันได้ |
| sub_no | varchar(4) | | | เลขย่อยแบบเต็ม 4 ตัว |
| valid_from | date | | | วันแรกที่ใช้เลขนี้ ถ้าโอนมา คือวันที่รับมูลค่าของการโอน (13) |
| valid_to | date | | ได้ | วันสุดท้ายที่ใช้ นับรวมวันนั้นด้วย ว่างคือยังใช้อยู่ ถ้าตัดออก คือวันตัดออก (14) |
| reason | varchar(40) | | | เช่น ซื้อเข้า, ระหว่างติดตั้ง, โอนเพราะผิด class |

### ams_move หนึ่งแถวต่อการย้ายหรือส่งมอบหนึ่งครั้ง

| ช่อง | ชนิด | key | null | ความหมาย |
|---|---|---|---|---|
| move_id | bigint | PK | | เลขวิ่ง ใช้ตัดสินเมื่อย้ายสองครั้งในวันเดียว |
| item_id | varchar(12) | → `ams_item` | | ชิ้นที่ย้าย |
| from_plant, from_location, from_room, from_holder | เหมือน `ams_item` | | ได้ | ต้นทาง ว่างทั้งสี่ช่องในแถวแรกของแต่ละชิ้น (7) |
| to_plant | varchar(4) | | | Plant ปลายทาง |
| to_location, to_room, to_holder | เหมือน `ams_item` | | ได้ | ปลายทาง ใส่ค่าครบทุกช่องแม้เปลี่ยนแค่ช่องเดียว |
| moved_on | date | | | วันที่ของย้ายจริง (7) |
| recorded_at | timestamptz | | | เวลาที่บันทึก |
| request_no | varchar(15) | → `ams_request` | ได้ | คำขอที่ทำให้ย้าย ว่างได้เฉพาะแถวแรก |

### ams_file รูปและเอกสารแนบ

ต้องมีอย่างน้อยหนึ่งช่องใน item_id, request_no และ line_id ตัดของออกแล้วไม่ลบไฟล์ (24)

| ช่อง | ชนิด | key | null | ความหมาย |
|---|---|---|---|---|
| file_id | bigint | PK | | เลขวิ่ง |
| item_id | varchar(12) | → `ams_item` | ได้ | ชิ้นในรูป |
| request_no | varchar(15) | → `ams_request` | ได้ | หลักฐานของคำขอ (14) |
| line_id | uuid | → `ams_count_line` | ได้ | รูปจากการนับ ของที่ไม่มีป้ายยังไม่มี item_id (19) |
| kind | varchar(40) | | | เช่น รูปป้าย, รูปทั้งเครื่อง, ใบรับมอบ, ใบกำกับภาษี, เล่มทะเบียนรถ, ใบรับซาก |
| taken_on | date | | ได้ | วันที่ถ่ายรูป |
| doc_no | varchar(40) | | ได้ | เลขที่บนเอกสาร (9) |
| doc_date | date | | ได้ | วันที่บนเอกสาร (9) |

### ams_tag และ ams_tag_print เลขป้ายกับการพิมพ์

คำสั่งสร้างและวิธีออกเลขอยู่บทที่ 18

| ช่องใน `ams_tag` | ชนิด | key | null | ความหมาย |
|---|---|---|---|---|
| tag_no | varchar(25) | PK | | เลขป้ายทุกเลขที่เคยออก ไม่ใช้ซ้ำ |
| reserved_for | varchar(60) | | | จองไว้ให้อะไร เช่น PR 10000310 |
| reserved_by | varchar(20) | | | คนจอง |
| reserved_at | timestamptz | | | เวลาที่จอง |
| closed_on | date | | ได้ | วันที่ปิดเลข ว่างคือจองหรือใช้อยู่ |
| closed_reason | varchar(60) | | ได้ | เหตุที่ปิด ต้องมีคู่กับ closed_on |

| ช่องใน `ams_tag_print` | ชนิด | key | null | ความหมาย |
|---|---|---|---|---|
| tag_no | varchar(25) | PK → `ams_tag` | | เลขที่พิมพ์ |
| copy_no | smallint | PK | | ใบที่ เริ่มจาก 1 |
| reason | varchar(40) | | | ใบแรก, ไหม้ หรือ หลุด |
| printed_by | varchar(20) | | | คนพิมพ์ |
| printed_at | timestamptz | | | เวลาที่พิมพ์ |

## คำขอ

### ams_request คำขอหนึ่งใบ

คนขอ คนอนุมัติ และคนลงบัญชีต้องเป็นคนละคน ให้ฐานข้อมูลช่วยกันด้วย (24)

| ช่อง | ชนิด | key | null | ความหมาย |
|---|---|---|---|---|
| request_no | varchar(15) | PK | | เช่น RQ-2027-0015 |
| type | varchar(20) | | | ประเภทคำขอ (13) |
| status | varchar(20) | | | สถานะ (24) |
| reason | varchar(200) | | | เหตุผลของผู้ขอ ถ้าเป็นตัดออก ต้องเป็น ขาย, ทำลาย หรือ หาย เพราะหลักฐานที่บังคับต่างกัน (14) |
| to_plant, to_location, to_room, to_holder | เหมือน `ams_item` | | ได้ | ปลายทางที่ขอ คนอนุมัติเห็นจากตรงนี้ เพราะ `ams_move` ยังไม่มีแถว |
| to_cost_center | varchar(10) | | ได้ | Cost center ใหม่ เฉพาะคำขอที่เปลี่ยนหน่วยงาน (13) |
| requested_by | varchar(20) | | | คนขอ |
| requested_on | date | | | วันที่ขอ ใช้เตือนคำขอที่ค้างนาน (24) |
| approved_by | varchar(20) | | ได้ | คนอนุมัติ มีค่าแล้วแต่สถานะยังเป็น รออนุมัติ คือรอปลายทางรับของ (7) |
| approved_on | date | | ได้ | วันที่อนุมัติ |
| confirmed_by | varchar(20) | | ได้ | คนที่ยืนยันรับของ |
| confirmed_at | timestamptz | | ได้ | เวลาที่กดยืนยัน |
| posted_by | varchar(20) | | ได้ | บัญชีสินทรัพย์ที่ลงรายการใน SAP |
| effective_on | date | | ได้ | วันที่มีผลที่ใช้ใน SAP เช่น วันที่ของออกจริงของคำขอตัดออก (14) วันที่ของถึงปลายทางอยู่ `ams_move` moved_on (13) |
| company_code | varchar(4) | | ได้ | บริษัทของเอกสาร SAP |
| fiscal_year | smallint | | ได้ | ปีบัญชีของเอกสาร เลขเดียวกันอาจใช้ซ้ำในปีอื่น (14) |
| sap_doc_no | varchar(10) | | ได้ | เลขเอกสาร SAP ขายด้วย `F-92` ให้เก็บใบฝั่งลูกหนี้ (14) |

### ams_request_item ชิ้นในคำขอ

| ช่อง | ชนิด | key | null | ความหมาย |
|---|---|---|---|---|
| request_no | varchar(15) | PK → `ams_request` | | คำขอ |
| item_id | varchar(12) | PK → `ams_item` | | ชิ้น ใบเดียวมีได้หลายชิ้น เช่น เก้าอี้ห้าตัวใน RQ-2027-0058 |
| prev_item_status | varchar(20) | | ได้ | สถานะก่อนเป็น รอตัดออก ไว้คืนเมื่อกลับรายการ (14) |

## สำเนาจาก SAP

### ams_sap_asset ค่าที่อ่านจาก SAP

เขียนได้เฉพาะ user ของตัวอ่าน (24) ช่องตั้งแต่ asset_class ถึง completeness เป็นหัวทะเบียน จึงซ้ำกันทุกแถวของเลขเดียวกัน รอบที่อ่าน area 15 ไม่ได้ขอหัวทะเบียน ให้คัดมาจากรอบของ area 01 (21) ตอนสร้างจริงแยกหัวกับมูลค่าเป็นสองตารางได้

| ช่อง | ชนิด | key | null | ความหมาย |
|---|---|---|---|---|
| company_code | varchar(4) | PK | | บริษัท |
| asset_no | varchar(12) | PK | | เลขหลักแบบเต็ม |
| sub_no | varchar(4) | PK | | เลขย่อยแบบเต็ม |
| area | varchar(2) | PK | | ชุดมูลค่า 01 หรือ 15 (4) |
| value_type | varchar(6) | PK | | posted หรือ plan (4) |
| value_date | date | PK | | วันที่ของยอด สิ้นงวดหรือสิ้นปี (16) |
| asset_class | varchar(8) | | | เช่น 00002000 |
| description | varchar(50) | | | ชื่อทางบัญชี |
| cost_center | varchar(10) | | ได้ | เช่น 0000001010 |
| plant, location, room, holder_no | เหมือน `ams_item` | | ได้ | สิ่งที่ SAP บอก ไว้เทียบกับ `ams_item` (20) |
| tag_no | varchar(25) | | ได้ | Inventory number ใน SAP |
| serial_no | varchar(18) | | ได้ | Serial number ใน SAP |
| quantity | numeric(13,3) | | ได้ | จำนวน ศูนย์หรือว่างให้นับเป็น 1 (23) |
| first_acq_date | date | | ได้ | รับมูลค่าครั้งแรก |
| deactivation_date | date | | ได้ | ตัดออกหรือโอนออก |
| completeness | smallint | | ได้ | 0 คือกรอกครบ ว่างจนกว่าทีม ABAP จะส่งช่องนี้มา (21) |
| dep_key | varchar(4) | | ได้ | เงื่อนไขค่าเสื่อมของ area นั้น (8) |
| life_years, life_periods | smallint | | ได้ | อายุใช้งาน ปีกับเศษเป็นงวด |
| dep_start | date | | ได้ | วันเริ่มคิดค่าเสื่อม |
| apc | numeric(23,2) | | | ราคาทุน |
| nbv | numeric(23,2) | | | มูลค่าสุทธิ |
| period_dep | numeric(23,2) | | ได้ | ค่าเสื่อมของงวดนั้น มีเฉพาะแถว posted (15) |
| read_at | timestamptz | | | เวลาที่อ่าน ต้องแสดงคู่กับยอดเสมอ (17) |

### ams_sap_event สิ่งที่เปลี่ยนใน SAP

| ช่อง | ชนิด | key | null | ความหมาย |
|---|---|---|---|---|
| event_id | bigint | PK | | เลขวิ่ง |
| company_code, asset_no, sub_no | เหมือน `ams_sap_asset` | | | ทะเบียนที่เปลี่ยน |
| kind | varchar(30) | | | เกิดเรื่องอะไร (21) |
| field | varchar(30) | | ได้ | ชื่อช่องของ `ams_sap_asset` ที่เปลี่ยน ว่างเมื่อเป็นทะเบียนใหม่หรือหาไม่เจอ |
| old_value, new_value | varchar(100) | | ได้ | ค่าเดิมกับค่าใหม่ ว่างได้ เพราะการกลับเป็นว่างก็เป็นเหตุการณ์ (12) |
| event_date | date | | ได้ | วันที่ตาม SAP ว่างถ้า SAP ไม่มีวันที่ของเรื่องนั้น |
| amount | numeric(23,2) | | ได้ | ราคาทุนหลังเปลี่ยน ยกเว้นแถว ตัดออก ให้เก็บราคาทุนก่อนตัด เพราะหลังตัดเป็นศูนย์ ต้องจดไว้เพราะสำเนาถูกเขียนทับทุกรอบ (1) |
| run_id | bigint | → `ams_sync_log` | | รอบที่พบ วันที่พบดูจาก started_at |

### ams_sync_log ผลการอ่านแต่ละรอบ

| ช่อง | ชนิด | key | null | ความหมาย |
|---|---|---|---|---|
| run_id | bigint | PK | | เลขรอบ |
| started_at | timestamptz | | | เวลาเริ่ม |
| finished_at | timestamptz | | ได้ | เวลาจบ ใส่ทั้งรอบที่สำเร็จและไม่สำเร็จ ว่างคือยังไม่จบ รอบใหม่ห้ามเริ่ม เว้นแต่ค้างเกินเวลาที่ตั้งไว้ ให้รอบใหม่ปิดเป็นไม่สำเร็จก่อน (24) |
| mode | varchar(10) | | | อ่านแบบไหน (21) |
| read_count | integer | | ได้ | จำนวนทะเบียนที่อ่านได้ |
| changed_count | integer | | ได้ | จำนวนทะเบียนที่เปลี่ยน ไม่ใช่จำนวนช่อง ว่างเมื่อรอบไม่ครบ |
| error | text | | ได้ | เหตุที่ไม่สำเร็จ รอบที่จบแล้วและช่องนี้ว่างคืออ่านครบ |

### ams_period งวดที่บัญชียืนยันแล้ว

หนึ่งแถวต่อหนึ่ง asset class ของงวดนั้น ยืนยันใหม่คือแก้แถวเดิม แล้วอ่านทั้งงวดซ้ำ (15)

| ช่อง | ชนิด | key | null | ความหมาย |
|---|---|---|---|---|
| company_code | varchar(4) | PK → `ams_company` | | บริษัท |
| area | varchar(2) | PK | | ชุดมูลค่า |
| fiscal_year | smallint | PK | | ปีบัญชี |
| period | smallint | PK | | งวด 1 ถึง 12 |
| asset_class | varchar(8) | PK | | เช่น 00002000 |
| dep_amount | numeric(23,2) | | | ค่าเสื่อมของงวดที่บัญชีใส่ ไว้เทียบกับผลรวม period_dep |
| confirmed_by | varchar(20) | | | บัญชีสินทรัพย์ที่ยืนยัน |
| confirmed_at | timestamptz | | | เวลาที่ยืนยัน เป็นสัญญาณให้เริ่มอ่าน |
| published_at | timestamptz | | ได้ | เวลาที่เผยแพร่ ว่างคือจออื่นยังแสดงยอดงวดก่อน |

### รหัสที่ลอกจาก SAP

แก้ในจอไม่ได้ รหัสที่หายไปจาก SAP ห้ามลบ ให้เปลี่ยน status เพราะประวัติย้ายเก่ายังอ้างถึง (3)

| ตาราง | ช่อง | ชนิด | key | ความหมาย |
|---|---|---|---|---|
| `ams_ref_plant` | plant | varchar(4) | PK | รหัส plant |
| | company_code | varchar(4) | | บริษัทที่ใช้ plant นี้ |
| | name | varchar(30) | | ชื่อจาก SAP |
| | status | varchar(20) | | เลือกใช้ได้หรือยัง |
| `ams_ref_location` | plant, location | varchar(4), varchar(10) | PK ทั้งสองช่อง | ที่ตั้งมีความหมายเมื่ออยู่คู่กับ plant |
| | name | varchar(40) | | ชื่อจาก SAP |
| | status | varchar(20) | | เลือกใช้ได้หรือยัง |
| `ams_ref_cost_center` | controlling_area, cost_center, valid_to | varchar(4), varchar(10), date | PK ทั้งสามช่อง | valid_to คือ `CSKS-DATBI` เก็บ 31.12.9999 ตามจริง ไม่แปลงเป็น null เพราะเป็นส่วนของ key |
| | valid_from | date | | วันแรกที่ใช้ได้ |
| | name | varchar(20) | | ชื่อจาก SAP |
| | status | varchar(20) | | เลือกใช้ได้หรือยัง |

## ส่งเข้า SAP และตรวจกับ SAP

### ams_outbox รายการที่ต้องเข้า SAP

| ช่อง | ชนิด | key | null | ความหมาย |
|---|---|---|---|---|
| message_id | bigint | PK | | เลขวิ่ง บอกลำดับการส่งของเลขเดียวกัน (22) |
| kind | varchar(30) | | | เรื่องที่ส่ง ตรงกับฟังก์ชันครอบที่จะเรียก (22) |
| company_code, asset_no, sub_no | เหมือน `ams_sap_link` | | | ทะเบียนที่จะแก้ |
| effective_on | date | | | วันที่มีผล รายการย้ายและส่งมอบใช้เป็น FROM_DATE (22) |
| request_no | varchar(15) | → `ams_request` | ได้ | คำขอต้นเรื่อง ว่างเมื่อไม่ได้เกิดจากคำขอ เช่น วันที่นับ |
| payload | jsonb | | | ค่าที่จะส่ง ห้ามแก้หลังส่งไม่ผ่าน (22) |
| status | varchar(20) | | | สถานะของรายการ |
| tries | smallint | | | จำนวนรอบที่ลอง เริ่มจาก 0 คนกดส่งซ้ำแล้วนับใหม่ |
| sent_at | timestamptz | | ได้ | เวลาที่ลองครั้งล่าสุด ว่างตลอดถ้าบัญชีคีย์ตามเอง |
| sap_msg_id | varchar(20) | | ได้ | กลุ่มข้อความ เช่น AA |
| sap_msg_no | varchar(3) | | ได้ | เลขข้อความ เช่น 003 |
| last_error | varchar(220) | | ได้ | ข้อความเต็มจาก SAP หรือเหตุผลของ AMS เมื่อไม่ได้ส่งหรือยกเลิก (22) |

### ams_freeze ช่วงที่งดส่ง

| ช่อง | ชนิด | key | null | ความหมาย |
|---|---|---|---|---|
| freeze_id | bigint | PK | | เลขวิ่ง |
| company_code | varchar(4) | → `ams_company` | | งดเฉพาะบริษัทนี้ (16) |
| reason | varchar(60) | | | เช่น ยกยอด, ปิดปี, รันค่าเสื่อม |
| starts_at | timestamptz | | | เริ่มงดส่ง ตั้งล่วงหน้าได้ |
| released_at | timestamptz | | ได้ | เวลาที่ปลด ว่างคือยังงดอยู่ ห้ามปลดเองตามนาฬิกา (16) |
| released_by | varchar(20) | | ได้ | คนที่กดปลด |

### ams_conflict ช่องที่สองระบบไม่ตรงกัน

| ช่อง | ชนิด | key | null | ความหมาย |
|---|---|---|---|---|
| conflict_id | bigint | PK | | เลขวิ่ง ช่องเดียวกันของชิ้นเดียวกันเปิดค้างได้เรื่องเดียว (20) |
| item_id | varchar(12) | → `ams_item` | | ชิ้น |
| field | varchar(30) | | | plant, location, room, holder_no, tag_no หรือ serial_no |
| ams_value, sap_value | varchar(30) | | ได้ | ค่าของสองฝั่งตอนที่พบ |
| found_at | timestamptz | | | เวลาที่รอบอ่านพบ |
| seen_value | varchar(30) | | ได้ | ค่าที่เห็นตอนไปดูของ เช่น ห้องที่สแกนป้าย ว่างเมื่อยังเป็น รอดูของ (20) |
| seen_by | varchar(20) | | ได้ | คนที่ไปดู |
| seen_at | timestamptz | | ได้ | เวลาที่สแกนหรือถ่ายรูป |
| status | varchar(20) | | | สถานะของเรื่อง |
| decision | varchar(20) | | ได้ | ผลตัดสิน ว่างจนกว่าจะตัดสิน และว่างตลอดถ้าค่ากลับมาตรงกันเอง (20) |
| decided_by | varchar(20) | | ได้ | ผู้ดูแลพื้นที่ หรือหัวหน้าแผนกถ้าเป็นผู้ถือครอง (20) |

### ams_recon_line ผลกระทบยอดรายเดือน

| ช่อง | ชนิด | key | null | ความหมาย |
|---|---|---|---|---|
| run_id | bigint | PK → `ams_sync_log` | | รอบอ่านที่ใช้เทียบ เทียบซ้ำหลังจับคู่ใหม่คือแก้แถวเดิม ค่าก่อนแก้อยู่ใน `ams_audit` |
| check_no | smallint | PK | | ข้อ 1 ถึง 6 ตามบทที่ 23 |
| asset_class | varchar(8) | PK | | หนึ่งแถวต่อหนึ่ง class |
| sap_value | numeric(23,2) | | ได้ | ยอดหรือจำนวนที่บัญชีใส่จากรายงาน SAP ว่างจนกว่าจะใส่ |
| ams_value | numeric(23,2) | | | ยอดหรือจำนวนที่ AMS รวมได้ |
| result | varchar(20) | | ได้ | ผลเทียบ ว่างจนกว่าจะมี sap_value |
| reason | varchar(200) | | ได้ | เหตุของส่วนต่าง ต้องมีเมื่อผลเป็น อธิบายแล้ว และเมื่อเคลียร์จากไม่ตรงจนเป็น ตรง (23) |
| owner | varchar(20) | | ได้ | คนตาม ต้องมีเมื่อผลเป็น อธิบายแล้ว |
| due_on | date | | ได้ | ครบกำหนดเคลียร์ เลยแล้วผลกลับเป็น ต้องเคลียร์ |
| closed_by | varchar(20) | | ได้ | บัญชีสินทรัพย์ที่ปิดข้อนี้ |
| closed_at | timestamptz | | ได้ | เวลาที่ปิด |

### ams_equi_link เลข equipment ของชิ้น

| ช่อง | ชนิด | key | null | ความหมาย |
|---|---|---|---|---|
| item_id | varchar(12) | → `ams_item` | | ผูกกับชิ้น ไม่ใช่กับเลขสินทรัพย์ (20) |
| equipment_no | varchar(18) | | | เต็ม 18 ตัว เช่น 000000000010000812 |
| valid_from | date | | | วันแรกที่ใช้ |
| valid_to | date | | ได้ | วันสุดท้าย ว่างคือยังใช้อยู่ |

## ตรวจนับ

วิธีใช้ทั้งสี่ตารางอยู่บทที่ 19

| ช่องใน `ams_count_round` | ชนิด | key | null | ความหมาย |
|---|---|---|---|---|
| round_no | varchar(15) | PK | | เช่น CR-2027-01 ยาวไม่เกิน 15 ตัว เพราะส่งเข้า Inventory note (22) |
| plant | varchar(4) | → `ams_ref_plant` | | หนึ่งรอบต่อหนึ่ง plant |
| status | varchar(20) | | | สถานะของรอบ เดินหน้าอย่างเดียว (19) |

| ช่องใน `ams_count_area` | ชนิด | key | null | ความหมาย |
|---|---|---|---|---|
| round_no | varchar(15) | PK → `ams_count_round` | | รอบ |
| location | varchar(10) | PK | | พื้นที่ที่นับ |
| counter | varchar(20) array | | | ชื่อผู้ใช้ของคนนับ พื้นที่ละสองคนขึ้นไป จึงเก็บเป็นชุด (19) |
| finished_at | timestamptz | | ได้ | เวลาที่กดจบพื้นที่ |
| signed_by | varchar(20) | | ได้ | หัวหน้าแผนกที่เซ็นรับผล |
| signed_at | timestamptz | | ได้ | เวลาที่เซ็น |

`ams_count_expected` คือรายการที่ล็อกไว้ตอนเริ่มนับ ไม่แก้อีกเลยจนปิดรอบ ช่องที่คัดลอกมาใช้ชนิดเดียวกับ `ams_item`

| ช่องใน `ams_count_expected` | ชนิด | key | null | ความหมาย |
|---|---|---|---|---|
| round_no | varchar(15) | PK → `ams_count_round` | | รอบ |
| item_id | varchar(12) | PK → `ams_item` | | ชิ้นที่ต้องนับ |
| location, room, holder_no | เหมือน `ams_item` | | ได้ | ค่า ณ เวลาที่ล็อก |
| item_status | varchar(20) | | | สถานะตอนล็อก ใช้คืนให้ชิ้นที่ตามจนเจอ (24) |

แถวใน `ams_count_line` เพิ่มได้อย่างเดียว ผลของชิ้นคือแถวล่าสุดตาม counted_at (19)

| ช่องใน `ams_count_line` | ชนิด | key | null | ความหมาย |
|---|---|---|---|---|
| line_id | uuid | PK | | โทรศัพท์สร้างเอง ส่งซ้ำแล้วไม่เกิดแถวซ้ำ |
| round_no | varchar(15) | → `ams_count_round` | | รอบ |
| item_id | varchar(12) | → `ams_item` | ได้ | ชิ้น ว่างได้เฉพาะผล นอกทะเบียน |
| result | varchar(20) | | | ผลนับ AMS ตัดสินให้ คนนับเลือกเองไม่ได้ |
| found_location | varchar(10) | | ได้ | ที่ตั้งที่เห็นของ ว่างเมื่อหาไม่เจอหรือยืนยันจากรูปของผู้ถือครอง |
| found_room | varchar(8) | | ได้ | ห้องที่เห็นของ |
| condition | varchar(20) | | ได้ | สภาพที่เห็น ว่างเมื่อหาไม่เจอ |
| confirm_method | varchar(10) | | ได้ | ยืนยันด้วยอะไร ว่างเมื่อหาไม่เจอ |
| counted_by | varchar(20) | | | คนนับ แถวหาไม่เจอใช้ชื่อคนที่จบพื้นที่ |
| counted_at | timestamptz | | | เวลาจากโทรศัพท์ |
| received_at | timestamptz | | | เวลาที่ server ได้รับ |
| recount_of | uuid | → `ams_count_line` | ได้ | แถวเดิมที่แถวนี้นับซ้ำ |

## สิทธิ์และค่าตั้ง

`ams_user_role` กับ `ams_audit` ไม่มีช่องไหนเหมาะเป็น key ให้ฐานข้อมูลออกเลขแถวให้

| ช่องใน `ams_user_role` | ชนิด | key | null | ความหมาย |
|---|---|---|---|---|
| user_id | varchar(20) | | | ชื่อผู้ใช้จากระบบล็อกอิน คนเดียวมีได้หลายแถว |
| role | varchar(20) | | | บทบาท (24) |
| company_code | varchar(4) | | ได้ | ว่างคือทุกบริษัท |
| plant, location | varchar(4), varchar(10) | | ได้ | พื้นที่ของผู้ดูแลพื้นที่ ว่างคือทุกพื้นที่ |
| cost_center | varchar(10) | | ได้ | แผนกของหัวหน้าแผนก ว่างคือทุกแผนก |
| valid_from | date | | | วันแรกที่ถือบทบาท |
| valid_to | date | | ได้ | วันสุดท้าย ว่างคือยังถืออยู่ |

| ช่องใน `ams_audit` | ชนิด | key | null | ความหมาย |
|---|---|---|---|---|
| table_name | varchar(40) | | | ตารางที่ถูกแก้ |
| row_key | varchar(100) | | | key ของแถว เช่น M-000012 |
| field | varchar(30) | | | ช่องที่แก้ เช่น name, status (24) |
| old_value, new_value | text | | ได้ | ค่าเดิมกับค่าใหม่ |
| changed_by | varchar(20) | | | คนแก้ หรือชื่อโปรแกรม |
| changed_at | timestamptz | | | เวลาที่แก้ |

| ช่องใน `ams_company` | ชนิด | key | null | ความหมาย |
|---|---|---|---|---|
| company_code | varchar(4) | PK | | บริษัท |
| main_area | varchar(2) | | | ชุดมูลค่าหลักที่ขึ้นจอ ตัวอย่างนี้คือ 01 (4) |
| last_closed_year | smallint | | | ปีล่าสุดที่ปิดแล้ว ตัวส่งใช้กันวันที่ในปีเก่า (16, 22) |
| started_on | date | | | วันตัดยอดของข้อมูลชุดแรก ตัวอย่างนี้คือ 31.12.2026 (23) |

| ช่องใน `ams_room` | ชนิด | key | null | ความหมาย |
|---|---|---|---|---|
| plant, location | varchar(4), varchar(10) | PK → `ams_ref_location` | | ที่ตั้งที่ห้องนี้อยู่ |
| room | varchar(8) | PK | | รหัสห้องที่ AMS ตั้งเอง ไม่เกิน 8 ตัว (3) |

::: dev สามตารางที่มีข้อบังคับมากกว่าในตาราง (PostgreSQL)
รันหลังสร้างตารางที่ถูกอ้างถึงแล้ว ส่วน `ams_item` กับ `ams_sap_link` อยู่บทที่ 5, `ams_tag` บทที่ 18 และข้อบังคับของที่ตั้งกับคำขออยู่บทที่ 24

```sql
create table ams_sap_asset (
  company_code varchar(4), asset_no varchar(12), sub_no varchar(4), area varchar(2),
  value_type varchar(6) check (value_type in ('posted', 'plan')), value_date date,
  asset_class varchar(8) not null, description varchar(50) not null, cost_center varchar(10),
  plant varchar(4), location varchar(10), room varchar(8), holder_no varchar(8),
  tag_no varchar(25), serial_no varchar(18), quantity numeric(13,3),
  first_acq_date date, deactivation_date date,
  completeness smallint check (completeness between 0 and 4),
  dep_key varchar(4), life_years smallint, life_periods smallint, dep_start date,
  apc numeric(23,2) not null, nbv numeric(23,2) not null,
  period_dep numeric(23,2) check (period_dep is null or value_type = 'posted'),
  read_at timestamptz not null,
  primary key (company_code, asset_no, sub_no, area, value_type, value_date)
);
create table ams_outbox (
  message_id bigint generated always as identity primary key,
  kind varchar(30) not null,
  company_code varchar(4) not null, asset_no varchar(12) not null, sub_no varchar(4) not null,
  effective_on date not null, request_no varchar(15) references ams_request,
  payload jsonb not null,
  status varchar(20) not null default 'รอส่ง'
    check (status in ('รอส่ง', 'ส่งแล้ว', 'SAP ไม่รับ', 'ยกเลิก')),
  tries smallint not null default 0, sent_at timestamptz,
  sap_msg_id varchar(20), sap_msg_no varchar(3), last_error varchar(220)
);
-- ตัวส่งถามทุกครั้งว่าเลขนี้มีรายการก่อนหน้าค้างอยู่ไหม
create index on ams_outbox (company_code, asset_no, sub_no, message_id)
  where status in ('รอส่ง', 'SAP ไม่รับ');
create table ams_count_line (
  line_id uuid primary key,                       -- โทรศัพท์สร้างมาให้
  round_no varchar(15) not null references ams_count_round,
  item_id varchar(12) references ams_item,
  result varchar(20) not null
    check (result in ('ตรง', 'ผิดที่', 'หาไม่เจอ', 'นอกทะเบียน')),
  found_location varchar(10), found_room varchar(8),
  condition varchar(20), confirm_method varchar(10),
  counted_by varchar(20) not null, counted_at timestamptz not null,
  received_at timestamptz not null default now(), recount_of uuid references ams_count_line,
  check (item_id is not null or result = 'นอกทะเบียน')
);
```
:::

## ค่าที่ใช้ได้ในช่องสถานะ

เก็บเป็นข้อความตามที่เขียนในตารางนี้ทุกตัว คำสั่ง SQL ในบทที่ 20, 22 และ 23 เทียบกับคำชุดนี้ ถ้าเปลี่ยนไปเก็บเป็นรหัส ต้องแก้คำสั่งเหล่านั้นด้วย

| ช่อง | ค่าที่ใช้ได้ | บท |
|---|---|---|
| `ams_item` status | ยังไม่ส่งมอบ, พร้อมใช้, ส่งซ่อม, ให้ยืม, หาไม่เจอ, รอตัดออก, ตัดออกแล้ว | 24 |
| `ams_request_item` prev_item_status | ยังไม่ส่งมอบ, พร้อมใช้, ส่งซ่อม, ให้ยืม, หาไม่เจอ คือสถานะที่ขอตัดออกได้ แต่ ยังไม่ส่งมอบ ใช้ได้เมื่อไม่ได้ผูกกับงานระหว่างก่อสร้าง | 14, 24 |
| `ams_count_expected` item_status | เหมือน status ของ `ams_item` ยกเว้น ตัดออกแล้ว เพราะไม่อยู่ในรายการที่ล็อก | 19 |
| `ams_item` no_sap_reason | รอบัญชี, ของเช่า, ลงเป็นค่าใช้จ่าย | 1, 19 |
| `ams_item` tax_kind | ประเภทในตารางอัตราสูงสุดของบทที่ 9 ให้นักบัญชีภาษียืนยันรายการก่อน | 9 |
| `ams_request` type | ย้ายที่, ส่งมอบ, เปลี่ยน cost center, ตัดออก และ โอนข้ามบริษัท ถ้ามีมากกว่าหนึ่งบริษัท | 13, 24 |
| `ams_request` status | ร่าง, รออนุมัติ, รอบัญชี, เสร็จ, ไม่อนุมัติ, ยกเลิก | 24 |
| `ams_request` reason ของคำขอตัดออก | ขาย, ทำลาย, หาย | 14 |
| `ams_outbox` kind | ย้ายและส่งมอบ, เลขป้ายและ serial number, ผลตรวจนับ | 22 |
| `ams_outbox` status | รอส่ง, ส่งแล้ว, SAP ไม่รับ, ยกเลิก | 22 |
| `ams_sap_asset` value_type | posted, plan | 4 |
| `ams_sync_log` mode | master, posted, year_end, single | 21 |
| `ams_conflict` status | รอดูของ, รอตัดสิน, ปิดแล้ว | 20 |
| `ams_conflict` decision | AMS ถูก, SAP ถูก | 20 |
| `ams_recon_line` result | ตรง, ต้องเคลียร์, อธิบายแล้ว | 23 |
| `ams_count_round` status | เตรียม, กำลังนับ, ตามของ, ปิดแล้ว | 19 |
| `ams_count_line` result | ตรง, ผิดที่, หาไม่เจอ, นอกทะเบียน | 19 |
| `ams_count_line` condition | ใช้งานอยู่, ไม่ได้ใช้, ชำรุด | 19 |
| `ams_count_line` confirm_method | สแกน, รูป, เอกสาร | 19, 24 |
| `ams_user_role` role | ผู้ถือครอง, ผู้ดูแลพื้นที่, หัวหน้าแผนก, บัญชีสินทรัพย์, ผู้ดูแลระบบ AMS, ผู้ตรวจสอบ | 24 |
| status ของ `ams_ref_plant`, `ams_ref_location` และ `ams_ref_cost_center` | ใหม่ รอเปิดใช้, ใช้อยู่, ปิดไม่ให้เลือก | 3 |

## ค่าที่ต้องแปลความ

### ค่าที่ SAP ส่งมา

Class กับ depreciation key ในตารางนี้เป็นค่าของบริษัทตัวอย่าง ให้เก็บเป็นค่าตั้งของ AMS ไม่เขียนไว้ในโปรแกรม

| ค่า | เจอที่ | แปลว่า | AMS ทำอะไร |
|---|---|---|---|
| 00000000 | ช่องวันที่ทุกช่อง | ไม่มีวันที่ | เก็บเป็น null |
| 99991231 | TO_DATE | ช่วงที่ยังไม่มีวันจบ | เก็บเป็น null ยกเว้นใน `ams_ref_cost_center` ซึ่งวันนี้เป็นส่วนของ key |
| 19000101 | FROM_DATE | ช่วงแรกของทะเบียน ระบบใส่ให้ | อย่าแสดงเป็นวันที่ติดตั้ง (7) |
| 00000000 | PERSON_NO | ไม่มีผู้ถือครอง | เก็บเป็น null |
| X หรือว่าง | ช่องติ๊กทุกช่อง เช่น DEACTIVATE, INCLUDE_IN_LIST | X คือติ๊ก ว่างคือไม่ติ๊ก | แปลงเป็นจริงกับเท็จ |
| 0 | `ANLA-ANEQS` | กรอกครบ | ผ่าน |
| 1 | `ANLA-ANEQS` | ไม่ครบ แต่ลงบัญชีได้ | ถือว่าไม่ครบ ส่งเข้าคิวบัญชี (6) |
| 2 | `ANLA-ANEQS` | ไม่ครบ ลงค่าเสื่อมหรือตัดออกไม่ได้ | เหมือนแถวบน |
| 3 | `ANLA-ANEQS` | ขาด cost center, internal order หรือ activity type | เหมือนแถวบน |
| 4 | `ANLA-ANEQS` | ขาดช่องของโครงการลงทุน [@ds-doma-aneqs] | เหมือนแถวบน |
| 00004000 | ASSETCLASS | งานระหว่างก่อสร้าง | สถานะทางบัญชีเป็น ยังสร้างหรือติดตั้งไม่เสร็จ (2, 11) |
| 00005000 | ASSETCLASS | มูลค่าต่ำที่เก็บแบบรวม | ยอมให้หลายชิ้นใช้เลขเดียว (5) |
| 0000 | DEP_KEY | ไม่คิดค่าเสื่อม | ค่าเสื่อมเป็น 0 ถือว่าปกติ (11) |
| 240000.00- | ยอดเงินในไฟล์ที่ ABAP เขียน | ค่าติดลบ เครื่องหมายอยู่ท้าย | แปลงเป็น -240000.00 (21) |
| 1 กับ 2 | `EKBE-VGABE` | 1 คือรับของ 2 คือรับ invoice [@ds-doma-vgabe] | จำนวนของ 1 มากกว่าของ 2 คือยังรอ invoice (10) |
| S, W, I | RETURN ช่อง TYPE | ผ่าน โดย W เป็นคำเตือน | อ่านค่าซ้ำก่อนเปลี่ยนเป็น ส่งแล้ว (22) |
| E, A | RETURN ช่อง TYPE | ไม่สำเร็จ | แยกตามเลขข้อความในบทที่ 22 |

### มูลค่าหนึ่งยอดต้องบอกสามอย่าง

ตัวอย่างคือเครื่องเชื่อมจุด 200012-0 ในวันที่ 05.07.2027 จอใช้ห้าแถวนี้จาก `ams_sap_asset` สองแถวล่างคือแถวสิ้นปีที่เก็บไว้

| area | value_type | value_date | nbv | มาจากรอบไหน |
|---|---|---|---:|---|
| 01 บัญชี | posted | 30.06.2027 | 1,060,000.00 | posted หลังบัญชียืนยันงวด 06 |
| 01 บัญชี | plan | 31.12.2027 | 940,000.00 | master ทุกเช้ามืด |
| 15 ภาษี | plan | 31.12.2027 | 944,876.71 | master เรียกอีกครั้งด้วย area 15 |
| 01 บัญชี | posted | 31.12.2026 | 1,180,000.00 | year_end หลังปิดปี 2026 |
| 15 ภาษี | posted | 31.12.2026 | 1,184,876.71 | year_end หลังปิดปี 2026 |

ใน SAP สองชนิดนี้อยู่คนละแท็บของ `AW01N` คือ Posted values กับ Planned values [@help-b4c46652] ส่วนรายงาน `AR01` กับ `AR02` เลือกด้วยช่อง Depreciation posted (17) แถวของ area 15 เห็นเฉพาะบัญชีสินทรัพย์ (24)

### สถานะทางบัญชีที่ AMS คิดเอง

ไม่มีช่องเก็บ ให้คำนวณตอนแสดง ไล่จากบนลงล่าง เข้าแถวไหนก่อนใช้แถวนั้น ค่าอ่านจากแถว plan ล่าสุดของ main_area (2, 21)

| เงื่อนไข | ขึ้นจอว่า |
|---|---|
| ชิ้นเป็น ตัดออกแล้ว ซึ่งแถวใน `ams_sap_link` ปิดไปแล้ว | ตัดออกหรือโอนออกแล้ว |
| ไม่มีแถวใน `ams_sap_link` ที่ valid_to ว่าง | ยังไม่มีเลข SAP พร้อม no_sap_reason |
| deactivation_date มีวันที่ | ตัดออกหรือโอนออกแล้ว |
| asset_class เป็นงานระหว่างก่อสร้าง | ยังสร้างหรือติดตั้งไม่เสร็จ |
| first_acq_date ว่าง | รอบัญชีลงมูลค่า |
| apc เป็น 0 | ไม่มีมูลค่า |
| นอกจากนั้น | มีมูลค่าแล้ว |

ชิ้นที่ได้ มีมูลค่าแล้ว แต่ยังไม่มีแถว posted เช่น ของที่เพิ่งซื้อเดือนนี้ ให้ช่องยอดเงินขึ้นว่า รอยืนยันงวด อย่าขึ้นเป็นศูนย์ (15)

### เรื่องที่เปลี่ยนใน SAP

ค่าของ kind ใน `ams_sap_event` มาจากการเทียบช่องไหน (21)

| kind | ช่องที่เทียบ | จากอะไร เป็นอะไร | event_date |
|---|---|---|---|
| ทะเบียนใหม่ | key สามช่อง | ไม่เคยมีเลขนี้ ถ้ามี Original asset เก็บเลขนั้นใน new_value | first_acq_date ถ้ามีมูลค่ามาแล้ว ไม่เช่นนั้นว่าง |
| มีมูลค่า | first_acq_date | ว่าง เป็น วันที่ | วันที่ใหม่ |
| ราคาทุนเปลี่ยน | apc | ยอดหนึ่ง เป็น อีกยอด | ว่าง |
| กลับรายการซื้อ | apc | ยอดหนึ่ง เป็น 0 โดยยังไม่ตัดออก | ว่าง |
| จำนวนเปลี่ยน | quantity | 50 เป็น 45 | ว่าง |
| ตัดออก | deactivation_date | ว่าง เป็น วันที่ รวมทั้งใบที่โอนออก | วันที่ใหม่ |
| กลับรายการตัดออก | deactivation_date | วันที่ เป็น ว่าง และ apc กลับมามียอด | ว่าง |
| cost center เปลี่ยน | cost_center | รหัสหนึ่ง เป็น อีกรหัส | FROM_DATE ของช่วงใหม่ |
| ที่ตั้งเปลี่ยน | plant, location หรือ room | ค่าหนึ่ง เป็น อีกค่า | FROM_DATE ของช่วงใหม่ |
| ผู้ถือครองเปลี่ยน | holder_no | รหัสหนึ่ง เป็น อีกรหัส | FROM_DATE ของช่วงใหม่ |
| หาไม่เจอใน SAP | key สามช่อง | เคยอ่านเจอ รอบนี้ไม่เจอ | ว่าง |
| ข้อมูลอื่นเปลี่ยน | ช่องอื่นที่เทียบ เช่น tag_no, serial_no หรือ dep_key | ค่าหนึ่ง เป็น อีกค่า | ว่าง |

## เรื่องที่โครงการต้องตัดสินเพิ่ม

พจนานุกรมนี้มีเฉพาะช่องที่บทต่าง ๆ ใช้ ก่อนสร้างตารางจริงยังมีเรื่องที่ขึ้นกับบริษัทของคุณ

| เรื่อง | ต้องตัดสินอะไร | บท |
|---|---|---|
| ไฟล์แนบ | ตัวไฟล์เก็บที่ไหน และเพิ่มช่องชี้ไปที่ไฟล์ ชื่อคนแนบ กับเวลาแนบ ใน `ams_file` | 24 |
| หลาย company code | เพิ่ม company_code ใน `ams_sync_log` เพราะแต่ละบริษัทอ่านและยืนยันงวดคนละเวลา | 16, 21 |
| หลายสกุลเงิน | เพิ่มช่องสกุลเงินใน `ams_sap_asset` และ `ams_period` ถ้ามี area เป็นสกุลเงินของกลุ่ม | 4 |
| ชื่อชุดมูลค่าบนจอ | ตารางตั้งค่าชื่อของแต่ละ area ต่อ company code | 4 |
| อนุมัติหลายคน | แยกผู้อนุมัติออกจาก `ams_request` เป็นตารางของตัวเอง | 24 |
| กติกาตาม class | Class ไหนเป็นงานระหว่างก่อสร้าง class ไหนเก็บแบบรวม และช่องบังคับ | 5, 6, 11 |
| แถว posted เก่า | เก็บทุกงวด หรือลบหลังเผยแพร่งวดใหม่แล้ว ส่วนแถวสิ้นปีเก็บตลอด | 15, 16 |
| ตามของหลังนับ | คนตาม วันครบกำหนด ความคืบหน้า และไฟล์ผลที่เซ็นแล้ว ยังไม่มีช่องเก็บ | 19 |
| คำของ kind | ช่องไหนควรมีคำของตัวเองแทน ข้อมูลอื่นเปลี่ยน เช่น เงื่อนไขค่าเสื่อม เลขป้าย และ serial number | 21 |
| ใช้ PM | รายการส่งของ equipment ต้องมีเลข equipment และต้องจดว่าเครื่องไหน PM เป็นเจ้าของที่ตั้ง | 20, 22 |
| ผู้ใช้ | ล็อกอินด้วยระบบไหน รหัสพนักงานใน holder_no เป็นชุดเดียวกับ SAP หรือไม่ และเก็บคู่ user_id กับรหัสพนักงานไว้ที่ไหน เพราะจอรับมอบของต้องเทียบคนที่ล็อกอินกับ to_holder | 7, 24 |
| แผนกของชิ้นที่ไม่มีเลข SAP | Cost center มีเฉพาะในสำเนาจาก SAP เครื่องเจียรกับของเช่าจึงไม่รู้ว่าหัวหน้าแผนกคนไหนเห็นและอนุมัติ และไม่มีราคาทุนให้เทียบวงเงิน ให้ตกลงว่าดูจากที่ตั้ง หรือเพิ่มช่องใน `ams_item` | 24 |
