# สแกนป้ายหนึ่งใบ แล้วเห็นเครื่องจักร

เช้าวันอังคารที่ 16 กุมภาพันธ์ 2027 ผู้ดูแลพื้นที่เชื่อมสแกนป้าย TC-MC-0012 ด้วยแอปตัวทดลอง จอเตือนว่าที่ตั้งไม่ตรงกับ SAP แอปอ่านจาก SAP ได้ห้อง W-01 ส่วน AMS จดไว้ว่าเครื่องเชื่อมจุดอยู่ห้อง W-02 และเครื่องก็ตั้งอยู่ตรงหน้าเขาในห้องนั้นจริง บัญชีเปิด `AS03` ดู ก็เห็น W-02 เพราะการย้ายเข้า SAP ไปตั้งแต่บ่ายเมื่อวาน ไม่มีใครคีย์ผิด

ที่ผิดคือโปรแกรม การย้ายเมื่อวานเปิดช่วงเวลาใหม่ในทะเบียน SAP จึงเก็บที่ตั้งไว้สองแถว แถวหนึ่งของช่วงก่อนย้าย อีกแถวของช่วงหลังย้าย โปรแกรมตัวทดลองไม่ได้บอกว่าต้องการแถวของวันไหน เลยได้ห้องเก่ามา

บทนี้ทำงานเดียวให้ครบทุกชั้น เริ่มจาก ABAP ที่อ่านทะเบียนให้ถูกวัน เปิดเป็นบริการ OData ซึ่งเป็นช่องทางให้โปรแกรมอื่นถามข้อมูลใน SAP ด้วย URL ให้เซิร์ฟเวอร์ของ AMS มาถาม แล้วขึ้นจอมือถือแบบ Fiori (แบบหน้าจอมาตรฐานของ SAP) ภาคต่อ ๆ ไปจะลงลึกทีละชั้น ส่วนเหตุผลว่าทำไม AMS ต้องมีตารางหรือสถานะแบบไหน อยู่ในคู่มือ SAP Asset Accounting บทที่ 18 ถึง 24

```flow
id: b01-path
caption: ทางเดินของการสแกนหนึ่งครั้ง แถวบนเกิดทุกครั้งที่สแกน แถวล่างเกิดเมื่อกดอ่านใหม่
colW: 184
gapX: 40
gapY: 44
nodes:
  - {id: tag, at: [0, 0], t: "ป้าย QR", s: "TC-MC-0012", k: start}
  - {id: ph, at: [1, 0], t: "จอสแกน", s: "บนโทรศัพท์", k: pp}
  - {id: srv, at: [2, 0], t: "เซิร์ฟเวอร์ของ AMS", s: "หาเครื่องจากเลขป้าย", k: ext}
  - {id: db, at: [3, 0], t: "ฐานข้อมูล AMS", s: "ของจริง กับสำเนาจาก SAP", k: table}
  - {id: gw, at: [2, 1], t: "SAP Gateway", s: "ZAMS_ASSET_V1_SRV", k: sap}
  - {id: abap, at: [1, 1], t: "ABAP", s: "เลือกแถวตามวันที่", k: sap}
  - {id: tab, at: [0, 1], t: "ANLA, ANLZ", s: "ทะเบียนกับที่ตั้ง", k: table}
edges:
  - [tag, ph]
  - [ph, srv]
  - [srv, db]
  - [srv, gw, OData, {o: b, i: t}]
  - [gw, abap, "", {o: l, i: r}]
  - [abap, tab, "", {o: l, i: r}]
```

การสแกนไม่รอ SAP จอแสดงข้อมูลจากฐานข้อมูลของ AMS ซึ่งมีสำเนาทะเบียนที่อ่านจาก SAP ไว้ตอนตีห้า ถ้าให้ทุกการสแกนวิ่งไปถาม SAP วันที่ SAP ปิดปรับปรุง คนหน้างานจะหาไม่ได้แม้แต่ว่าเครื่องตรงหน้าชื่ออะไร

เลขเครื่อง ชื่อ และวันที่เป็นข้อมูลสมมติชุดเดียวกับคู่มือ Asset Accounting โค้ดทั้งหมดอยู่ในโฟลเดอร์ `docs/sap-ams-build/app` ของ repo นี้ ชื่อไฟล์พิมพ์ไว้เหนือโค้ดทุกก้อน จุดสามจุดคือส่วนที่ตัดออก

::: note อะไรรันแล้ว อะไรยังไม่ได้รัน
ฝั่งเว็บรันและทดสอบบนคอมพิวเตอร์แล้ว ภาพจอถ่ายจากแอปตัวอย่างที่สแกน QR ผ่านกล้องจำลอง ยังไม่ได้ลองกับโทรศัพท์จริง

ฝั่ง ABAP ตรวจไวยากรณ์ของ 7.50 ด้วย `abaplint` และรันกับของจำลอง ทั้งตาราง การตรวจสิทธิ์ และ class ของ SAP Gateway ที่เราเขียนแทนเอง จึงยังไม่ได้พิสูจน์ว่าเข้ากับ Gateway จริง จอ SAP ในบทวาดตามเอกสาร
:::

## ก่อนเริ่มต้องมีอะไรพร้อม

| ต้องมี | ใครเตรียม | ถ้าขาด |
|---|---|---|
| ป้ายที่ QR เก็บลิงก์ลงท้ายด้วยเลขป้าย | ผู้ดูแลพื้นที่ (คู่มือ Asset Accounting บทที่ 18) | สแกนไม่ได้ ต้องพิมพ์เลขเอง |
| SAP Gateway (ส่วนของ SAP ที่รับคำขอ OData) เปิดใช้แล้ว และคุณมีสิทธิ์ใช้ `SEGW` | Basis | หยุดที่ขั้นที่ 2 ระหว่างที่รอ ให้ใช้ SAP จำลองในขั้นที่ 5 ไปก่อน |
| User AMSRFC01 ชนิด System ที่ดู asset class ที่ติดป้ายได้ | ทีมสิทธิ์ของ SAP (คู่มือ Asset Accounting บทที่ 22) | SAP ไม่ตอบข้อมูลให้ AMS |
| สิทธิ์เรียกบริการ OData (S_SERVICE) ของ AMSRFC01 | ทีมสิทธิ์ของ SAP หลังจบขั้นที่ 2 ตารางสิทธิ์ในคู่มือ Asset Accounting ยังไม่มีข้อนี้ | คุณลองเองผ่าน แต่ AMS เรียกไม่ได้ |
| Node.js 22.18 ขึ้นไปบนเครื่องที่ใช้เขียนโปรแกรม | คุณเอง | รันไฟล์ TypeScript ตรง ๆ ไม่ได้ |

## ขั้นที่ 1 ให้ ABAP อ่านทะเบียนของวันที่ถูกต้อง

ข้อมูลของเครื่องหนึ่งเครื่องอยู่สองตาราง `ANLA` เก็บสิ่งที่ไม่ผูกกับวันที่ เช่น ชื่อ เลขป้าย และ asset class มีหนึ่งแถวต่อหนึ่งทะเบียน [@ds-anla] ส่วน `ANLZ` เก็บสิ่งที่เปลี่ยนตามเวลา เช่น cost center ที่ตั้ง และห้อง โดยมีวันสิ้นสุดของช่วงเป็นส่วนหนึ่งของคีย์ [@ds-anlz] เมื่อย้ายห้องด้วยการเปิดช่วงใหม่ เครื่องเชื่อมจุดจึงมีสองแถว

| `ANLZ-ADATU` ตั้งแต่ | `ANLZ-BDATU` ถึง | `ANLZ-STORT` ที่ตั้ง | `ANLZ-RAUMN` ห้อง |
|---|---|---|---|
| 01.01.1900 | 14.02.2027 | WELD | W-01 |
| 15.02.2027 | 31.12.9999 | WELD | W-02 |

โปรแกรมตัวทดลอง join สองตารางด้วยเลขสินทรัพย์แล้วใช้ `SELECT SINGLE` คำสั่งนี้หยิบมาแถวเดียว ถ้ามีหลายแถวที่เข้าเงื่อนไข จะได้แถวไหนก็ไม่แน่นอน [@abap-750-single] ตอนรันไม่มี error ให้เห็น ก่อนย้ายมันจึงดูถูกต้อง แล้วเริ่มผิดในวันที่มีคนย้ายเครื่อง ตัวตรวจ `SLIN` (Extended Program Check) เตือนเมื่อ `SELECT SINGLE` ระบุแถวไม่ชัด ให้รันก่อนส่งงานทุกครั้ง โค้ดข้างล่างก็อาจถูกเตือนเหมือนกันเพราะเทียบเป็นช่วงวันที่ แต่ข้อนี้ตั้งใจ

สร้าง class สองตัวตามลำดับ ตัวแรก ZCX_AMS_ASSET เป็น exception (สัญญาณว่าทำต่อไม่ได้ พร้อมสาเหตุ) มีสามสาเหตุ คือ ไม่มีทะเบียน ไม่มีสิทธิ์ และไม่มีที่ตั้งของวันที่ถาม ตัวที่สองเป็นตัวอ่าน แยกออกจากบริการ OData เพื่อให้โปรแกรมอื่นใช้กติกาเลือกวันเดียวกัน

```abap app/abap/src/zcl_ams_asset_reader.clas.abap
METHOD read.
  SELECT SINGLE anlkl, txt50, invnr, sernr, deakt
    FROM anla
    WHERE bukrs = @iv_company_code
      AND anln1 = @iv_asset_no
      AND anln2 = @iv_sub_no
    INTO @DATA(ls_anla).
  IF sy-subrc <> 0.
    RAISE EXCEPTION TYPE zcx_ams_asset
      EXPORTING reason = zcx_ams_asset=>not_found.
  ENDIF.

  AUTHORITY-CHECK OBJECT 'A_S_ANLKL'
    ID 'BUKRS' FIELD iv_company_code
    ID 'ANLKL' FIELD ls_anla-anlkl
    ID 'ACTVT' FIELD '03'.
  IF sy-subrc <> 0.
    RAISE EXCEPTION TYPE zcx_ams_asset
      EXPORTING reason = zcx_ams_asset=>not_authorized.
  ENDIF.

  SELECT SINGLE kostl, werks, stort, raumn
    FROM anlz
    WHERE bukrs =  @iv_company_code
      AND anln1 =  @iv_asset_no
      AND anln2 =  @iv_sub_no
      AND adatu <= @iv_key_date
      AND bdatu >= @iv_key_date
    INTO @DATA(ls_anlz).
  IF sy-subrc <> 0.
    RAISE EXCEPTION TYPE zcx_ams_asset
      EXPORTING reason = zcx_ams_asset=>no_interval.
  ENDIF.
...
```

ส่วนที่ตัดออกคือการใส่ค่าที่อ่านได้ลงใน rs_asset ทีละช่อง

- **ตัวทดลองขาดสองบรรทัดที่เทียบวันที่** ช่วงของ `ANLZ` ต่อกันโดยไม่ซ้อน เงื่อนไขคู่นี้จึงได้ไม่เกินหนึ่งแถว ถ้าไม่ได้เลยให้แจ้งเป็นสาเหตุ อย่าส่งห้องว่างกลับไป
- **ผู้เรียกส่งวันที่มาเอง** ไม่ใช้ `sy-datum` ในนี้ AMS จะได้ถามย้อนหลังได้ และทดสอบได้โดยไม่ต้องรอให้ถึงวันจริง
- **ตรวจสิทธิ์ในโค้ด** เพราะ `SELECT` ไม่ตรวจให้ A_S_ANLKL เป็น authorization object (สิทธิ์หนึ่งก้อนของ SAP) ที่คุมตาม company code กับ asset class [@help-e75af552] เปิด `SU21` ดูชื่อช่องของมันก่อน เพราะถ้าพิมพ์ชื่อช่องผิด ผลจะออกมาเหมือนคนเรียกไม่มีสิทธิ์ [@abap-750-auth]

ก่อนทำขั้นต่อไป ลองเรียก method นี้ด้วยสามวัน กด Test ที่ class ใน `SE24` แล้วใส่เลขสินทรัพย์พร้อมศูนย์ให้ครบ 12 ตัว ในระบบของคุณไม่มีเครื่องนี้ ให้หาใน `SE16` ตาราง `ANLZ` ว่าทะเบียนไหนมีสองแถวที่ห้องต่างกัน ถ้าไม่มี ให้ย้ายห้องสินทรัพย์ทดสอบหนึ่งใบใน `AS02` โดยเปิดช่วงใหม่ (คู่มือ Asset Accounting บทที่ 7) แล้วใช้วันของใบนั้นแทน

| วันที่ถาม | ต้องได้ห้อง | ทดสอบอะไร |
|---|---|---|
| 14.02.2027 | W-01 | วันสุดท้ายของช่วงเก่า |
| 15.02.2027 | W-02 | วันแรกของช่วงใหม่ |
| 16.02.2027 | W-02 | วันที่สแกน |

ถ้าสองวันแรกได้ห้องเดียวกัน ให้นับแถวใน `ANLZ` ก่อน ถ้ามีแถวเดียว แปลว่ามีคนพิมพ์ทับช่วงเดิมแทนการเปิดช่วงใหม่ ถ้ามีสองแถว เงื่อนไขวันที่ยังไม่ทำงาน

## ขั้นที่ 2 เปิดเป็นบริการ OData

**OData** เป็นมาตรฐานของ API บนเว็บ ถามด้วย URL แล้วได้คำตอบเป็น JSON เราออกแบบบริการใน SAP Gateway Service Builder (`SEGW`) ด้วยคำสามคำ **entity type** คือโครงของข้อมูลหนึ่งแถว **property** คือช่องในแถวนั้น และ **entity set** คือชื่อชุดข้อมูลที่ใช้เรียกใน URL

คู่มือ Asset Accounting บทที่ 21 เสนอให้เริ่มด้วย BAPI แล้วเพิ่ม OData ทีหลัง เล่มนี้ใช้ OData ตั้งแต่แรก เพราะเซิร์ฟเวอร์ของเราเขียนด้วย Node.js ซึ่ง SAP เลิกดูแลตัวเชื่อม RFC แล้ว

### สร้าง structure

ใน `SE11` สร้าง structure (โครงของหนึ่งแถว ไม่มีข้อมูลอยู่ข้างใน) ชื่อ ZAMS_S_ASSET มี 13 ช่องตามตาราง ใช้ data element ของ SAP อย่าใช้ CHAR ลอย ๆ ไม่เช่นนั้น Gateway จะไม่รู้ว่าช่องไหนเป็นวันที่

| ช่อง | Data element | ช่อง | Data element |
|---|---|---|---|
| company_code | BUKRS | serial_no | AM_SERNR |
| asset_no | ANLN1 | deactivation_date | DEAKT |
| sub_no | ANLN2 | cost_center | KOSTL |
| key_date | ADATU | plant | WERKS_D |
| asset_class | ANLKL | location | STORT |
| description | TXA50_ANLT | room | RAUMNR |
| tag_no | INVNR_ANLA | | |

ผู้ถือครองยังไม่อยู่ในรุ่นนี้ เครื่องเชื่อมไม่มีคนถือประจำ บทที่ 7 จะเพิ่มให้

### สร้าง project และนำเข้า structure

1. ใน `SEGW` กด Create ตั้งชื่อ ZAMS_ASSET_V1 ใส่คำอธิบาย เลือกชนิด Service with SAP Annotations และ generation strategy เป็น Standard [@help-92732c51] ช่วงทดลองเลือก Local Object เลข V1 เผื่อวันที่ต้องเปลี่ยนหน้าตาคำตอบ จะได้เปิด V2 คู่กันโดยของเดิมไม่พัง
2. คลิกขวาที่ Data Model เลือก Import > DDIC Structure หน้าแรกใส่ชื่อ Asset เลือก Entity Type ใส่ ZAMS_S_ASSET และติ๊ก Create Default Entity Set ระบบจะสร้าง entity set ชื่อ AssetSet ให้ด้วย [@help-f3dc2251]
3. หน้าที่สองเลือกครบ 13 ช่อง หน้าที่สามติ๊ก Is Key ให้ company_code, asset_no, sub_no และ key_date แล้วแก้ชื่อทุกช่องเป็นตัวเล็กตามตาราง กด Finish
4. ดับเบิลคลิก Properties แล้วติ๊ก Nullable (ยอมให้ว่าง) ที่ deactivation_date เพราะเครื่องส่วนใหญ่ยังไม่ถูกตัดออก [@help-ea0437ca]

```sapgui
id: b01-segw
caption: ช่องของ entity type Asset หลังนำเข้า structure แสดง 8 จาก 13 ช่อง
tcode: SEGW
title: SAP Gateway Service Builder
body:
  - cols2:
      - - tree:
            - {t: ZAMS_ASSET_V1, i: 0}
            - {t: Data Model, i: 1}
            - {t: Entity Types, i: 2}
            - {t: Asset, i: 3}
            - {t: Properties, i: 4, leaf: true, n: 1}
            - {t: Entity Sets, i: 2}
            - {t: AssetSet, i: 3, leaf: true}
            - {t: Service Implementation, i: 1}
            - {t: AssetSet, i: 2}
            - {t: GetEntity (Read), i: 3, leaf: true, n: 4}
            - {t: Runtime Artifacts, i: 1}
            - {t: Service Maintenance, i: 1}
      - - table:
            sel: false
            cols: [{h: Name, w: 14}, {h: Is Key, w: 6, n: 2}, {h: Edm Core Type, w: 13}]
            rows:
              - [company_code, X, Edm.String]
              - [asset_no, X, Edm.String]
              - [sub_no, X, Edm.String]
              - [key_date, X, {v: Edm.DateTime, n: 3}]
              - [description, "", Edm.String]
              - [tag_no, "", Edm.String]
              - [location, "", Edm.String]
              - [room, "", Edm.String]
notes:
  - "ดับเบิลคลิกแล้วตารางด้านขวาจึงขึ้น"
  - "สี่ช่องนี้รวมกันต้องชี้ได้คำตอบเดียว"
  - "วันที่เป็นส่วนหนึ่งของคีย์ เพราะเครื่องเดียวกันคนละวันได้คำตอบคนละชุด"
  - "งานอ่านหนึ่งแถว ใช้ในหัวข้อถัดไป"
```

ชื่อคอลัมน์มาจากเอกสารของ Service Builder [@help-97dc2251] จอจริงมีคอลัมน์มากกว่านี้ และการจัดวางอาจต่างไป SAP แนะนำให้ตั้งชื่อ property แบบ CompanyCode [@help-d5a32651] เล่มนี้ใช้ company_code ตามที่ตกลงไว้ในคู่มือ Asset Accounting บทที่ 21 จะเลือกแบบไหนก็ได้ แต่ต้องเป็นแบบเดียวกันทุกบริการ

### ใส่โค้ดของเรา

1. กด Generate Runtime Objects แล้วรับชื่อที่ระบบเสนอ ชื่อบริการคือชื่อ project ต่อด้วย _SRV [@help-09742c51] จึงได้ ZAMS_ASSET_V1_SRV
2. กาง Service Implementation แล้วกาง AssetSet คลิกขวาที่ GetEntity (Read) เลือก Go to ABAP Workbench [@help-bedb2251]
3. ใน class ที่ชื่อลงท้ายด้วย _DPC_EXT เลือก method ASSETSET_GET_ENTITY สั่ง redefine คือเขียนโค้ดของเราแทนของที่ระบบสร้างไว้ แล้ว Activate

ให้เขียนเฉพาะใน class นี้ เพราะเมื่อกด Generate ใหม่ โค้ดในนี้ยังอยู่ [@help-634e2251]

```abap app/abap/src/zcl_zams_asset_v1_dpc_ext.clas.abap
METHOD assetset_get_entity.
  DATA ls_key TYPE zcl_zams_asset_v1_mpc=>ts_asset.
  io_tech_request_context->get_converted_keys( IMPORTING es_key_values = ls_key ).

  TRY.
      DATA(ls_asset) = NEW zcl_ams_asset_reader( )->read(
        iv_company_code = ls_key-company_code
        iv_asset_no     = ls_key-asset_no
        iv_sub_no       = ls_key-sub_no
        iv_key_date     = ls_key-key_date ).
    CATCH zcx_ams_asset INTO DATA(lx_asset).
      RAISE EXCEPTION TYPE /iwbep/cx_mgw_busi_exception
        EXPORTING
          textid           = /iwbep/cx_mgw_busi_exception=>business_error
          message          = CONV #( lx_asset->reason )
          http_status_code = COND #( WHEN lx_asset->reason = zcx_ams_asset=>not_authorized
                                     THEN '403' ELSE '404' ).
  ENDTRY.

  er_entity = CORRESPONDING #( ls_asset ).
ENDMETHOD.
```

method นี้ทำแค่สองอย่าง คือแกะคีย์จาก URL กับแปลง exception ของเราเป็นคำตอบ HTTP ข้อความใน message จะไปอยู่ในคำตอบ และเรากำหนดเลขสถานะ HTTP เองได้ [@help-f2a12651]

### เปิดใช้และลอง

บริการที่สร้างเสร็จยังเรียกไม่ได้ ให้เปิด `/IWFND/MAINT_SERVICE` กด Add Service ใส่ชื่อบริการกับ System Alias (ชื่อที่ Gateway ใช้เรียกระบบ SAP ที่เก็บข้อมูล) แล้วเลือกจากรายการ [@help-859b2451] ถ้า Gateway อยู่ในระบบเดียวกัน มักใช้ชื่อ LOCAL [@help-8433ff55] ถ้าไม่ใช่ ให้ถาม Basis จากนั้นลองใน `/IWFND/GW_CLIENT`

```sapgui
id: b01-client
caption: ถามเครื่องเชื่อมจุด ณ วันที่ 16.02.2027 ได้ห้อง W-02
tcode: /IWFND/GW_CLIENT
title: SAP Gateway Client
menu: [SAP Gateway Client, Edit, Metadata, System, Help]
apptb: [{t: Execute, n: 2}, Add URI Option]
body:
  - rows:
      - [{l: HTTP Method, v: GET, w: 6}]
      - [{l: Request URI, v: "/sap/opu/odata/sap/ZAMS_ASSET_V1_SRV/AssetSet(", w: 66, n: 1}]
      - [{l: "", v: "company_code='1000',asset_no='000000200012',sub_no='0000',", w: 66}]
      - [{l: "", v: "key_date=datetime'2027-02-16T00%3A00%3A00')?$format=json", w: 66}]
  - group: HTTP Response
    rows:
      - [{l: "~status_code", v: "200", w: 6, ro: true, n: 3}]
    table:
      sel: false
      cols: [{h: Property, w: 16}, {h: Value, w: 34}]
      rows:
        - [asset_no, {v: "200012", n: 4}]
        - [key_date, {v: "/Date(1802736000000)/", n: 5}]
        - [description, Spot welding machine 35 kVA]
        - [location, WELD]
        - [room, W-02]
notes:
  - "พิมพ์ต่อกันเป็นบรรทัดเดียว เลขสินทรัพย์ครบ 12 ตัว เลขย่อยครบ 4 ตัว ส่วน %3A คือเครื่องหมาย : ใน URL"
  - "กดแล้วคำตอบขึ้นด้านขวาของจอจริง ภาพนี้ย้ายลงมาให้อ่านง่าย"
  - "200 คือสำเร็จ เลขอื่นดูตารางของหัวข้อนี้"
  - "ศูนย์ข้างหน้าอาจหายไป เหตุผลอยู่ในขั้นที่ 3"
  - "วันที่ใน JSON เป็นมิลลิวินาทีนับจากปี 1970 ตามเวลา UTC"
```

คำตอบจริงเป็น JSON ที่ห่อด้วย d อีกชั้น [@help-0386097b] ตารางใน [](#fig:b01-client) แกะออกมาให้ดูง่าย เปลี่ยนวันที่ใน URI เป็น 14 แล้วกด Execute ใหม่ ห้องต้องเปลี่ยนเป็น W-01

`/IWFND/GW_CLIENT` เรียกด้วย user ที่คุณล็อกอินอยู่ ผ่านที่นั่นจึงยังไม่ได้แปลว่า AMS เรียกได้ ให้ทีมสิทธิ์เพิ่ม S_SERVICE ของบริการนี้ใน role ของ AMSRFC01 เป็น TADIR Service, R3TR สองรายการ คือ IWSG กับ IWSV [@help-4a5d2251] เพราะ OData V2 ตรวจสองรอบแม้ Gateway อยู่ในระบบเดียวกัน [@help-c6dd8387] แล้วลองเรียกจากเครื่องที่จะรัน AMS ด้วย user นั้น

```
curl -g -u AMSRFC01 "https://<server>/sap/opu/odata/sap/ZAMS_ASSET_V1_SRV/AssetSet(company_code='1000',asset_no='000000200012',sub_no='0000',key_date=datetime'2027-02-16T00%3A00%3A00')?\$format=json&sap-client=100"
```

ถ้าไม่ได้ 200 ให้อ่านข้อความในคำตอบก่อนดูเลข เพราะเลขเดียวกันมีได้หลายสาเหตุ และบางสาเหตุเกิดก่อนมาถึงโค้ดของเรา

| สถานะและข้อความ | แปลว่า | ใครแก้ หรือดูที่ไหน |
|---|---|---|
| 401 | SAP ไม่รับ user หรือรหัสผ่าน หรือเรียกผิด client | ทีมสิทธิ์ของ SAP ห้ามลองรหัสซ้ำ ๆ เพราะ SAP จะล็อก user |
| 403 No authorization for this asset | เรียกบริการได้ แต่ไม่มีสิทธิ์ดู asset class นี้ | ทีมสิทธิ์ของ SAP เพิ่ม asset class ใน A_S_ANLKL |
| 403 หรือ 404 ที่พูดถึง service หรือ ICF node | บริการยังไม่เปิดใช้ หรือพิมพ์ชื่อบริการผิด | คนที่ทำขั้นที่ 2 |
| 403 ข้อความอื่น | น่าจะยังไม่มี S_SERVICE | ทีมสิทธิ์ของ SAP |
| 404 Asset not found | ไม่มีทะเบียนนี้ หรือส่งเลขไม่ครบ | ผู้ดูแลระบบ AMS หาสาเหตุก่อน แล้วค่อยถามฝ่ายบัญชีสินทรัพย์ |
| 404 No location for this date | มีทะเบียน แต่ไม่มีช่วงที่ครอบวันที่ถาม | ผู้ดูแลระบบ AMS เทียบกับ `ANLZ` |
| 500 | มักเป็นโค้ด ABAP ล้ม | `/IWFND/ERROR_LOG` ถ้าเป็น short dump ดูต่อใน `ST22` [@help-0ff5ff50] |

ข้อความสามแบบที่เป็นของเรามาจาก ZCX_AMS_ASSET ส่วนเลขสถานะก่อนถึงโค้ดของเราอาจต่างกันตามรุ่น ให้จดของระบบคุณไว้ตอนลอง

## ขั้นที่ 3 ให้เซิร์ฟเวอร์ของ AMS เป็นคนถาม SAP

ขั้นที่ 3 กับ 4 ไม่ต้องพิมพ์ตาม โค้ดครบอยู่ใน app/server และ app/web อ่านให้เข้าใจแล้วไปรันในขั้นที่ 5

โทรศัพท์ไม่เรียก SAP เอง ถ้าเรียกเอง รหัสผ่านของ AMSRFC01 ต้องไปอยู่ในโทรศัพท์ทุกเครื่อง และ SAP ต้องเปิดให้มือถือเข้าถึงได้ ให้เซิร์ฟเวอร์ของ AMS ถามแทน รหัสผ่านจะอยู่ที่เดียว

```ts app/server/sap.ts
/** Today in Thailand as 2027-02-16, whatever clock the server runs on. */
export const today = (now = new Date()) =>
  new Intl.DateTimeFormat('en-CA', { timeZone: 'Asia/Bangkok' }).format(now);
...
export async function readAsset(key: AssetKey, keyDate: string): Promise<Omit<SapCopy, 'readAt'>> {
  const path = `${SERVICE}/AssetSet(company_code='${key.companyCode}',asset_no='${key.assetNo}'`
    + `,sub_no='${key.subNo}',key_date=datetime'${keyDate}T00%3A00%3A00')?$format=json${CLIENT}`;
  if (loginRefused) throw new SapError('login', 'stopped after a refused login, restart AMS with the right password');
  let res: Response;
  try {
    res = await fetch(sapUrl() + path, {
      headers: { authorization: LOGIN, accept: 'application/json' },
      signal: AbortSignal.timeout(5000),
    });
  } catch (e) {
    throw new SapError('unreachable', String((e as Error).cause ?? e));
  }
  const body = await res.json().catch(() => null);
  if (res.status === 401) loginRefused = true;      // more attempts would lock the user in SAP
  if (!res.ok) {
    const why = body?.error?.message?.value ?? `HTTP ${res.status}`;
    throw new SapError(OUR_ERRORS[why] ?? (res.status === 401 ? 'login' : 'service'), why);
  }
  const d = body?.d;
  if (!d?.asset_no) throw new SapError('service', 'SAP answered 200 without an asset');
```

- **วันนี้ต้องเป็นวันนี้ของไทย** เซิร์ฟเวอร์ส่วนใหญ่ตั้งนาฬิกาเป็น UTC ซึ่งช้ากว่าไทยเจ็ดชั่วโมง ตีห้าของวันที่ 15 ซึ่งเป็นวันย้าย ใน UTC ยังเป็นสี่ทุ่มของวันที่ 14 ถ้าไม่ระบุเขตเวลา รอบอ่านตอนตีห้าจะได้ห้อง W-01 แล้วสำเนาผิดไปทั้งวัน
- **รอไม่เกินห้าวินาที** คนยืนถือโทรศัพท์อยู่หน้าเครื่อง ถ้า SAP ช้าให้บอกแล้วใช้สำเนาเดิมไปก่อน
- **ล็อกอินไม่ผ่านแล้วหยุด** ถ้าปล่อยให้ทุกคนกดซ้ำ SAP จะล็อก AMSRFC01 แล้วงานอื่นของ AMS หยุดตามไปด้วย (คู่มือ Asset Accounting บทที่ 22)
- **คำตอบ 200 ก็ต้องตรวจ** เพราะอาจเป็นหน้าล็อกอินที่ไม่ใช่ JSON

### เลขที่มีศูนย์นำหน้า

SAP เก็บเลขสินทรัพย์เป็น 000000200012 แต่คำตอบอาจเป็น 200012 เพราะช่องนี้มี conversion exit ชื่อ ALPHA คือกติกาของ SAP ที่ตัดศูนย์ข้างหน้าก่อนแสดง และเติมกลับเมื่อรับเข้า

ขาออก Gateway แปลงให้เอง ส่วนขาเข้า เอกสารของ SAP สองหน้าพูดไม่ตรงกัน หน้าหนึ่งบอกว่าไม่แปลงค่าใน URL [@help-c4a32651] อีกหน้าบอกว่า `get_converted_keys` ที่เราใช้แปลงให้ [@help-e3fb2651] ถ้าระบบของคุณเป็นแบบแรก AMS ที่เก็บเลขสั้นไว้แล้วเอาไปถามรอบหน้าจะได้ Asset not found ทั้งที่ทะเบียนยังอยู่ SAP จำลองของเราทำตัวแบบแรก

```ts app/server/sap.ts
/** SAP keeps 000000200012, but SAP Gateway may send 200012. Codes with letters stay as they are. */
const zeros = (value: string, length: number) => /^\d+$/.test(value) ? value.padStart(length, '0') : value;
```

ให้เติมศูนย์กลับทุกครั้งที่รับ และส่งเลขเต็มเสมอ จะถูกทั้งสองแบบ แล้วตัดศูนย์เฉพาะตอนแสดงบนจอ เลขย่อยกับ cost center ก็ใช้กติกาเดียวกัน

### API สองตัวที่จอเรียก

| จอเรียก | เซิร์ฟเวอร์ทำ | ถ้า SAP ล่ม |
|---|---|---|
| GET /api/tags/TC-MC-0012 | หาเครื่องจากเลขป้าย ส่งข้อมูลพร้อมสำเนาจาก SAP | ไม่กระทบ |
| POST /api/items/M-000012/refresh | ถาม SAP ทันที ถ้าสำเร็จจึงทับสำเนาและเวลาอ่าน | สำเนากับเวลาเดิมยังอยู่ จอบอกเหตุ |

ก่อนทับสำเนา ระบบจริงต้องเทียบของเก่ากับใหม่แล้วจดสิ่งที่เปลี่ยนแบบเดียวกับรอบตีห้า ถ้าไม่จด รอบเช้าวันถัดไปจะไม่เห็นว่ามีอะไรเปลี่ยน (คู่มือ Asset Accounting บทที่ 21) แอปตัวอย่างยังข้ามขั้นนี้ บทที่ 3 จะเพิ่มให้

## ขั้นที่ 4 ทำจอสแกนกับหน้าเครื่อง

จอใช้ UI5 Web Components ซึ่งเป็นชุดปุ่ม ช่องกรอก และแถบข้อความที่ SAP ทำตามแบบ Fiori ใช้กับ React ได้และเป็น open source [@gh-ui5wc] คนที่ใช้ Fiori อยู่แล้วจึงคุ้นหน้าตา โดย AMS ไม่ต้องผูกกับรุ่นของ UI5 ในระบบ SAP

```shot
id: b01-phone
caption: สแกนเครื่องเชื่อมจุดเช้าวันที่ 16.02.2027 จากจอแรกถึงหน้าเครื่อง
tag: ภาพจากแอปตัวอย่าง ข้อมูลสมมติ
images:
  - {file: start.png, alt: "จอสแกนป้าย มีปุ่มใหญ่หนึ่งปุ่มและช่องพิมพ์เลขป้าย", t: จอสแกน, w: 264, marks: [{x: 91, y: 22, n: 1}, {x: 74, y: 37.5, n: 2}]}
  - {file: camera.png, alt: "กล้องกำลังส่องป้าย มีกรอบแดงล้อมรอบ QR", t: กล้อง, w: 264, marks: [{x: 17, y: 28, n: 3}]}
  - {file: machine.png, alt: "หน้าเครื่องแสดงชื่อ ที่ตั้ง และข้อมูลใน SAP", t: หน้าเครื่อง, w: 264, marks: [{x: 74, y: 33, n: 4}, {x: 74, y: 62.6, n: 5}, {x: 5, y: 95.5, n: 6}]}
notes:
  - "งานหลักมีปุ่มเดียว ทำให้สูงเพื่อกดง่าย"
  - "ทางสำรองอยู่จอเดียวกัน ไม่ซ่อนไว้ในเมนู"
  - "ให้ QR อยู่ในกรอบ อ่านได้แล้วกล้องปิดเอง"
  - "ที่ตั้งตาม AMS คือที่ที่คนยืนยันว่าเห็นของ"
  - "ทุกค่าจาก SAP มีเวลาอ่านกำกับ คนดูจะรู้ว่าเก่าแค่ไหน"
  - "ใช้เมื่อสงสัยว่าบัญชีเพิ่งแก้ เวลาอ่านจะเปลี่ยนเป็นตอนที่กด"
```

หน้าเครื่องในบทนี้มีแค่ส่วนที่ต้องใช้ตอนสแกน หน้าเต็มมีสี่แท็บตามคู่มือ Asset Accounting บทที่ 24 และจะทำในบทที่ 12

ก่อนเอาข้อความจาก QR ไปใช้ ต้องแปลงเป็นเลขป้ายด้วยกติกาเดียว ทั้งจอและเซิร์ฟเวอร์ใช้ไฟล์เดียวกัน

```ts app/shared/tag.ts
const TAG = /^TC-[A-Z]{2}-\d{4}$/;

/** Text from the QR code or from the keyboard -> tag number, or null when it is not one of ours. */
export function tagFromScan(text: string): string | null {
  const last = text.trim().split(/[?#]/)[0].split('/').pop() ?? '';
  const tag = last.trim().toUpperCase();
  return TAG.test(tag) ? tag : null;
}
```

ฟังก์ชันนี้ดูแค่ท้ายลิงก์และไม่เปิดลิงก์ QR ที่มีคนเอามาแปะทับจึงพาไปเว็บอื่นไม่ได้ ถ้าท้ายลิงก์ไม่ใช่รูปแบบเลขป้าย จอจะขึ้นว่าไม่ใช่ป้ายของบริษัท แต่ถ้าลงท้ายด้วยเลขป้ายของเครื่องอื่น โปรแกรมจับไม่ได้ คนสแกนต้องเทียบชื่อบนจอกับของตรงหน้า และเพราะไม่ดูชื่อโดเมน วันที่บริษัทเปลี่ยนโดเมน ป้ายเก่าจึงยังสแกนได้

ถ้าส่องป้ายด้วยกล้องของโทรศัพท์เอง ลิงก์ก็พาไปหน้าเครื่องได้ เพราะแอปอ่านเลขป้ายจากท้าย URL ตอนเปิดด้วย

UI5 มีหน้าต่างสแกนสำเร็จรูปชื่อ BarcodeScannerDialog เปิดกล้องและถอดรหัส QR ให้ [@npm-ui5-fiori] แต่ถ้าเปิดกล้องไม่ได้ มันส่งมาแค่ข้อความภาษาอังกฤษของเบราว์เซอร์ เราจึงขอใช้กล้องเองก่อนหนึ่งครั้ง จะได้บอกคนใช้ได้ว่าต้องทำอะไร

```ts app/web/ScanPage.tsx
async function startCamera() {
  setProblem('');
  try {
    const stream = await navigator.mediaDevices.getUserMedia({ video: { facingMode: 'environment' } });
    stream.getTracks().forEach(t => t.stop());
    if (!busy.current) setCamera(true);
  } catch (e) {
    const denied = (e as Error).name === 'NotAllowedError';
    setProblem(text(new ApiError(denied ? 'camera_denied' : 'camera')));
  }
}
```

ถ้าเปิด AMS จากโทรศัพท์ด้วย http ธรรมดา `navigator.mediaDevices` จะไม่มีเลย เราลองกับ Chromium แล้วได้ผลแบบนี้ บนเครื่องที่ใช้เขียนโปรแกรมกลับใช้ได้ เพราะ localhost ได้รับยกเว้น ให้ขอที่อยู่เว็บแบบ HTTPS จากไอทีไว้ก่อนถึงบทที่ 15 ซึ่งเป็นบทที่จะลองกับโทรศัพท์จริง

### เปิดกล้องไม่ได้ SAP ไม่ตอบ และที่ตั้งไม่ตรง

ข้อความบนจอต้องบอกว่าเกิดอะไรและทำอะไรต่อได้ ถ้าคนใช้แก้เองไม่ได้ ให้บอกด้วยว่าต้องแจ้งใคร และไม่ลบข้อมูลที่ยังใช้ได้ออกจากจอ

```shot
id: b01-trouble
caption: สามกรณีที่ต้องลองก่อนให้หน้างานใช้
tag: ภาพจากแอปตัวอย่าง ข้อมูลสมมติ
images:
  - {file: denied.png, alt: "จอสแกนแจ้งว่ายังไม่ได้อนุญาตให้ใช้กล้อง", t: ไม่ได้อนุญาตให้ใช้กล้อง, w: 264}
  - {file: sapdown.png, alt: "หน้าเครื่องแจ้งว่า SAP ไม่ตอบ แต่ยังแสดงข้อมูลรอบก่อน", t: "กดอ่านใหม่ตอน SAP ไม่ตอบ", w: 264}
  - {file: prototype.png, alt: "หน้าเครื่องเตือนว่าที่ตั้งไม่ตรงกับ SAP", t: "ที่ตั้งใน SAP ไม่ตรง อย่างในเรื่องเปิดบท", w: 264}
```

ภาพขวาสุดของ [](#fig:b01-trouble) คือสิ่งที่เห็นในตอนต้นบท แถบเตือนทำงานถูกแล้ว มันเทียบห้องที่จดไว้ใน AMS กับห้องในสำเนาจาก SAP ที่ผิดคือค่าที่บริการส่งมา ถ้าแก้โค้ดแล้วยังขึ้น ให้ไล่ตามนี้

1. กดอ่านใหม่ก่อน เพราะสำเนาอาจเก่า
2. ดูว่าการย้ายส่งถึง SAP แล้วหรือยัง รายการอาจยังค้างอยู่ใน `ams_outbox` หรือคำขอยังเป็น รอบัญชี (คู่มือ Asset Accounting บทที่ 7 และ 20)
3. ถ้าไม่มีอะไรค้าง แปลว่ามีคนแก้ห้องใน `AS02` ให้ผู้ดูแลพื้นที่ไปดูของแล้วตัดสิน

ของที่ถูกยกไปโดยไม่มีใครแจ้ง แถบนี้จับไม่ได้ เพราะทั้งสองระบบยังบอกห้องเดิมเหมือนกัน ต้องรอเจอตอนตรวจนับ

## ขั้นที่ 5 รันทั้งเส้นบนเครื่องของคุณ

ไม่มีระบบ SAP ก็รันได้ ในโฟลเดอร์ app มี SAP จำลองที่ตอบ URL เดียวกับ Gateway โดยเรียกโค้ด ABAP ของขั้นที่ 1 กับ 2 ที่แปลงเป็น JavaScript แล้ว การแปลงครั้งแรกต้องต่ออินเทอร์เน็ต พิมพ์ทีละบรรทัดในหน้าต่างแรก

```
cd docs/sap-ams-build/app
npm ci
npm run abap:build
npm run build
npm run mock-sap
```

บรรทัดสุดท้ายต้องขึ้น simulated SAP on 8000 แล้วค้างอยู่ เปิดหน้าต่างที่สองแล้วเข้าโฟลเดอร์เดิม

```
AMS_NOW=2027-02-16T09:12:00+07:00 npm start
```

ถ้าใช้ PowerShell บน Windows ให้พิมพ์แบบนี้แทน

```
$env:AMS_NOW='2027-02-16T09:12:00+07:00'; npm start
```

AMS_NOW ตั้งวันของเรื่องให้ AMS ถ้าไม่ตั้ง AMS จะถามห้องของวันนี้จริง ๆ ซึ่งก่อนวันที่ 15.02.2027 เครื่องยังอยู่ห้อง W-01 กดอ่านใหม่แล้วจอจะเตือนว่าที่ตั้งไม่ตรง

เปิด http://localhost:8080 แล้วสแกนป้ายในรูปนี้ด้วยกล้องของคอมพิวเตอร์ หรือพิมพ์ TC-MC-0012

```shot
id: b01-label
caption: ป้ายของเครื่องเชื่อมจุด ใช้ลองสแกนได้จากจอหรือจากกระดาษ
tag: ป้ายตัวอย่าง
images:
  - {file: label.png, alt: "ป้าย TC-MC-0012 เครื่องเชื่อมจุด พร้อม QR ที่เก็บลิงก์ของป้าย", w: 330}
```

1. หน้าเครื่องขึ้น เวลาอ่านเป็น 16.02.2027 05:00
2. กด อ่านใหม่ เวลาเปลี่ยนเป็น 09:12 ห้องยังเป็น W-02
3. ปิด SAP จำลองด้วย Ctrl+C แล้วกดอีกครั้ง ต้องขึ้นว่า SAP ไม่ตอบ และเวลายังเป็น 09:12
4. เปิด SAP จำลองใหม่ แล้วถามด้วยวันก่อนย้าย ต้องได้ W-01 รหัสผ่านของ SAP จำลองคือ demo

```
curl -g -u AMSRFC01:demo "http://localhost:8000/sap/opu/odata/sap/ZAMS_ASSET_V1_SRV/AssetSet(company_code='1000',asset_no='000000200012',sub_no='0000',key_date=datetime'2027-02-14T00%3A00%3A00')"
```

ถ้าอยากเห็นกรณีไม่มีสิทธิ์ ให้เปิด SAP จำลองด้วย `SAP_CLASSES=00003200 npm run mock-sap` ซึ่งให้ดูได้แค่ class คอมพิวเตอร์ แล้วกดอ่านใหม่

| คำสั่ง | ตรวจอะไร | ผลที่ได้ |
|---|---|---|
| npm run abap:lint | ไวยากรณ์ ABAP ของ 7.50 | ไม่พบข้อผิดพลาด |
| npm run abap:test | เลือกแถวตามวันที่ และสาเหตุที่อ่านไม่ได้ | ผ่าน 7 ข้อ |
| npm test | เลขป้าย วันของไทย ศูนย์นำหน้า และคำตอบแปลก ๆ จาก SAP | ผ่าน 9 ข้อ |
| npm run e2e (ต้องติดตั้ง Playwright เพิ่ม) | สแกนผ่านกล้องจำลองบนจอขนาดโทรศัพท์ | ผ่าน 11 ข้อ |

คำสั่งสุดท้ายใช้ภาพป้ายแทนภาพจากกล้อง มีทั้งป้ายสะอาด ป้ายที่เปื้อนทับ QR บางส่วน และ QR ของเว็บอื่น แต่ไม่ได้แทนแสงและมือสั่นของหน้างาน

ถ้ามีระบบทดสอบของ SAP และอยากลองต่อ อ่านกล่องเตือนของหัวข้อนี้ก่อน แล้วตั้งตัวแปร SAP_URL, SAP_CLIENT, SAP_USER และ SAP_PASSWORD ก่อนเปิด AMS แล้วแก้เลขสินทรัพย์ใน `server/store.ts` เป็นใบที่มีจริงในระบบนั้น ถ้าใบรับรองของ SAP ออกโดยบริษัทเอง ให้ตั้ง NODE_EXTRA_CA_CERTS ชี้ไปที่ไฟล์ใบรับรองด้วย ห้าม commit รหัสผ่าน

::: warn แอปตัวอย่างยังไม่มีล็อกอิน
ใครเปิดหน้าเว็บได้ก็เห็นข้อมูลได้ แอปจึงรับเฉพาะคนที่นั่งอยู่หน้าเครื่องของคุณ อย่าเปิดให้เครื่องอื่นเข้าหรือต่อกับ SAP ที่มีข้อมูลจริง จนกว่าจะทำบทที่ 10 (user ที่ใช้เชื่อม) กับบทที่ 12 (ล็อกอินและสิทธิ์)

- เมื่อมีล็อกอินแล้ว คนที่สแกนของที่ไม่ได้ดูแลต้องเห็นแค่ชื่อ รูป และผู้ดูแลพื้นที่ (คู่มือ Asset Accounting บทที่ 24) ภาพในบทนี้คือสิ่งที่ผู้ดูแลพื้นที่เห็น
- ตัวอย่างใช้ user กับรหัสผ่านเพื่อให้ลองง่าย สำหรับเซิร์ฟเวอร์ที่เรียก Gateway นั้น SAP แนะนำใบรับรอง X.509 [@help-c4812151]
- ข้อมูลของ AMS อยู่ในหน่วยความจำ ปิดโปรแกรมแล้วกลับเป็นค่าเดิม บทที่ 2 จะเปลี่ยนเป็น PostgreSQL
:::

## ผลไม่ถูก ไล่หาที่ไหนก่อน

ไล่จากโทรศัพท์ไปหา SAP ทีละชั้น

| อาการ | ดูที่ไหนก่อน | มักเป็นเพราะ |
|---|---|---|
| ปุ่มสแกนไม่เปิดกล้อง | ที่อยู่เว็บขึ้นต้นด้วย https ไหม | เปิดด้วย http หรือเคยกดไม่อนุญาต |
| กล้องเปิดแต่ไม่อ่าน | ส่องป้ายใบอื่น | QR ขาดหรือเล็กไป ให้พิมพ์เลขแทนแล้วแจ้งพิมพ์ป้ายใหม่ |
| ไม่พบเลขป้ายนี้ในระบบ | แถวของเลขนี้ใน `ams_tag` | จองไว้แต่ยังไม่มีใครรับของเข้า AMS หรือเป็นเลขที่ปิดไปแล้ว แอปตัวอย่างยังไม่มีตารางนี้ จึงบอกได้แค่ว่าไม่พบ |
| ห้องใน SAP เป็นห้องเก่า | ถามวันเดียวกันใน `/IWFND/GW_CLIENT` | ถ้าได้ห้องใหม่ สำเนายังไม่ได้อ่านใหม่ ถ้าได้ห้องเก่า การย้ายยังไม่ถึง SAP หรือโค้ดเลือกแถวผิด |
| รอบตีห้าได้ห้องเก่า กดอ่านใหม่ตอนสายแล้วถูก | วันที่ที่รอบตีห้าส่งไป | เซิร์ฟเวอร์ใช้วันของ UTC |
| อ่านครั้งแรกได้ ครั้งต่อไปขึ้นว่าไม่มีทะเบียน | เลขสินทรัพย์ที่ AMS เก็บไว้ ครบ 12 ตัวไหม | เก็บเลขที่ถูกตัดศูนย์แล้ว |
| เพิ่ม property แล้วคำตอบยังไม่มีช่องนั้น | กด Generate Runtime Objects แล้วหรือยัง | ถ้ากดแล้ว ให้เปิด $metadata ของบริการหนึ่งครั้ง Gateway จะตรวจโครงใหม่ [@help-6a06d8c4] ถ้ายังไม่มา ใช้ Goto > Cleanup of Model Cache ใน `/IWFND/MAINT_SERVICE` [@help-bb2bfe50] |

::: check ก่อนไปบทต่อไป
- ถามบริการด้วยวันก่อนย้ายกับวันย้าย ได้คนละห้อง
- user ที่ไม่มีสิทธิ์ดู asset class ของเครื่องได้ 403 ไม่ใช่คำตอบว่าง
- AMSRFC01 เรียกบริการได้จากเครื่องที่รัน AMS ไม่ใช่แค่คุณเรียกได้ใน `/IWFND/GW_CLIENT`
- ปิด SAP แล้วยังสแกนและเห็นหน้าเครื่องได้
- ไม่มีรหัสผ่านหรือ URL ของ SAP อยู่ในไฟล์ที่ส่งไปที่โทรศัพท์
:::
