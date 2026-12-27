# ข้อมูลกลางของเล่ม (ทุกบทใช้ชุดเดียวกัน ห้ามเปลี่ยนตัวเลข)

ผู้อ่าน: key user, functional consultant มือใหม่ถึงกลาง, ABAP developer ที่ใช้ **SAP GUI** ทั้ง ECC 6.0 และ S/4HANA on-premise
เนื้อหาหลักเขียนให้ใช้ได้ทั้งสองระบบ จุดที่ต่างกันใส่กล่อง `::: s4`

S/4HANA Finance 1605 (SAP_FIN 730 บน ERP 6.0 EHP8) เปลี่ยนเฉพาะฝั่งบัญชี คนอ่านรุ่นนี้ทำตาม ECC หัวกล่อง s4 ทุกกล่องต้องมีคำว่า S/4HANA กล่องที่ใช้กับรุ่นนี้ด้วยลงท้ายหัวกล่องว่า `(รวม 1605)` ข้อที่ใช้ได้ข้อเดียวขึ้นต้นว่า `**รวม 1605:**` คำว่า S/4HANA เฉย ๆ หมายถึงรุ่นเต็ม ก่อนติดป้ายให้เปิดหน้าเดียวกันในคลังรุ่น 1605: `https://help.sap.com/doc/e931a357ce5ca30be10000000a44147b/3.6/en-US/<เลขหน้า 32 ตัว>.html` (key ลงท้าย `-1605`)


## บริษัทตัวอย่าง (สมมติ): บริษัท ไทยแคบิเนต จำกัด ผลิตตู้เหล็ก
| สิ่ง | ค่า |
|---|---|
| ระบบ / Client | S4D / 100 |
| Company Code | 1000 (THB, ปีบัญชี = ปีปฏิทิน งวดปัจจุบัน 12/2026) |
| Plant | 1000 โรงงานระยอง, 1100 คลังกระจายสินค้าบางนา (valuation area = plant) |
| Storage Location ใน plant 1000 | RM01 วัตถุดิบ, SF01 กึ่งสำเร็จรูป, FG01 สินค้าสำเร็จรูป, SP01 อะไหล่ (plant 1100 มี FG01) |
| Purch. Org / Purch. Group | 1000 / 101 |
| Sales Org / Distr. Channel / Division | 1000 / 10 / 00 |
| MRP Controller | 001 |
| Vendor / Customer | 100001 Siam Steel Supply / 200001 Bangkok Office Mart |
| ผู้ใช้ | MMUSER01 |

## วัสดุตัวอย่าง
| Material | Type | Description | UoM | Matl Group | Val. Class | Price Control / ราคา (THB ต่อ 1 หน่วย) | MRP |
|---|---|---|---|---|---|---|---|
| RM-STEEL-001 | ROH | Steel sheet 1.2 mm | KG (Order Unit TO, 1 TO = 1,000 KG) | RM01 | 3000 | V / 45.00 | PD, lot size EX, rounding value 500, F, Plnd Deliv. Time 14, GR 1 |
| SF-FRAME-001 | HALB | Cabinet frame welded | PC | SF01 | 7900 | S / 700.00 | PD, EX, E |
| FG-CABINET-001 | FERT | Steel cabinet 2 doors | PC | FG01 | 7920 | S / 1,000.00 (ขาย 1,450.00) | PD, EX, E, strategy group 40 |
| TG-LOCK-001 | HAWA | Cabinet lock set | PC | TG01 | 3100 | V / 120.00 | VB reorder point 200, F |
| PK-CARTON-001 | VERP | Carton box cabinet | PC | PK01 | 3050 | V / 30.00 | PD, F |
| SP-BEARING-001 | ERSA | Bearing 6204 | PC | SP01 | 3040 | V / 850.00 | VB, F |
| NV-GLOVE-001 | UNBW | Safety gloves | PAA | NV01 | ไม่มี (คุมจำนวน ไม่คุมมูลค่า) | ไม่มี | ND |
| NS-PEN-001 | NLAG | Office pen | PC | NS01 | ไม่มี (ไม่คุมสต็อก) | ไม่มี | ไม่มี |

BOM: FG-CABINET-001 1 PC = SF-FRAME-001 1 PC + TG-LOCK-001 1 PC + PK-CARTON-001 1 PC · SF-FRAME-001 1 PC = RM-STEEL-001 12 KG
ต้นทุน: SF = เหล็ก 12 × 45 = 540 + ค่าแรง/เครื่อง 160 = **700** · FG = 700 + 120 + 30 + ประกอบ 150 = **1,000**

## ตัวอย่าง moving average ที่ใช้ทั้งเล่ม (RM-STEEL-001)
สต็อกตั้งต้น 1,000 KG มูลค่า 45,000 (45.00) → รับ PO 500 KG ที่ 48.00 = 24,000 → 1,500 KG มูลค่า 69,000 ราคาใหม่ **46.00**
→ invoice มา 49.00 ต่อ KG (24,500) ส่วนต่าง 500 วิ่งเข้าสต็อกเพราะของยังอยู่ครบ → มูลค่า 69,500 ราคาใหม่ **46.33**

## เลขเอกสารตัวอย่าง
PR 10000123 · PO 4500001234 · Material document 5000005678 · Invoice 5105601234 · Production order 1000789 · Sales order 12345 · Delivery 80004567 · Billing 90003456

## G/L ตัวอย่าง (สมมติ ต้องบอกผู้อ่านทุกครั้งว่าเป็นเลขตัวอย่าง)
| Transaction key | บัญชี | ใช้กับ |
|---|---|---|
| BSX | 1130100 RM · 1130200 HALB · 1130300 FERT · 1130400 HAWA · 1130500 VERP · 1130600 ERSA | สินค้าคงเหลือตาม valuation class |
| WRX | 2110900 | GR/IR |
| PRD | 5190100 | ผลต่างราคา |
| GBB-VBR | 5110100 | เบิกใช้ |
| GBB-VAX | 5200100 | ต้นทุนขาย |
| GBB-AUF | 5210100 | รับของจากการผลิต |
| เจ้าหนี้ | 2110100 | จาก vendor master |
| ลูกหนี้ · ภาษีขาย | 1120100 · 2140100 | จาก customer master / tax code |
| รายได้ในประเทศ · ส่วนลด | 4100100 (อีกกลุ่ม 4100200) · 4190100 | `VKOA` |

## เส้นเวลาเดียวของทุกบท (ธันวาคม 2026)
| วัน | เหตุการณ์ | เอกสาร |
|---|---|---|
| 01.12 | ใบขายตู้ 100 PC, MRP เสนอเหล็ก 500 KG, แปลงเป็น PO | SO 12345 · PR 10000123 · PO 4500001234 |
| 15.12 | รับเหล็ก 500 KG (0.5 TO) ที่ 48.00 | 5000005678 |
| 17.12 | บันทึก invoice 24,500 (invoice date 16.12, 14 days net ครบกำหนด 30.12) | 5105601234 |
| 21-23.12 | ผลิตโครง 100 PC | Production order 1000788 (SF-FRAME-001) |
| 24-28.12 | ผลิตตู้ 100 PC ทยอยรับเข้า FG01 รับงวดแรก 10 PC | Production order 1000789 (FG-CABINET-001) |
บทที่ยกตัวอย่างนอกเส้นเวลานี้ (เช่น บทที่ 20 ขาย 10 PC จากสต็อก) ต้องใช้เลขเอกสารอื่น หรือบอกว่าเป็นอีกสถานการณ์ ห้ามใช้เลขเดิมกับจำนวนหรือวันที่อื่น

## ค่าผลิตและต้นทุนที่ใช้ร่วมกัน
- In-house production: FG-CABINET-001 = 2 วันทำงาน, SF-FRAME-001 = 3 วันทำงาน · PK-CARTON-001 PDT 7, GR 1 · สต็อก TG-LOCK-001 = 320 PC (`FX` 300)
- Work center WELD01 (โครง) แรงงานและเครื่อง 1.6 ชั่วโมงต่อ PC × 100 = 160 · ASSY01 (ตู้) setup 1 ชั่วโมงต่อล็อต × 500 + แรงงาน 1 ชั่วโมงต่อ PC × 100 · Costing Lot Size ของตู้ 10 → 50 + 100 = 150 ต่อ PC · cost center 1010 (ฝ่ายผลิต)
- เบิกเหล็ก 1,200 KG เข้าโครงวันที่ 21.12 คือหลัง invoice (17.12) ราคา MAP = 69,500 / 1,500 → 55,600 บาท ต้นทุนมาตรฐาน 54,000 ส่วนต่างที่ settle = 1,600 (ตัวเลข 46.00 ใช้เฉพาะตัวอย่างที่บอกชัดว่า invoice ยังไม่เข้า)
- สต็อก TG-LOCK-001 รวมทุกประเภท 320 PC
- ข้อความราคาใน invoice สูงเกิน: `M8 082` เมื่อเกินขีดจำกัดเป็นจำนวนเงิน, `M8 083` เมื่อเกินเป็นเปอร์เซ็นต์

## เลขบท (ใช้อ้างข้ามบทด้วยคำว่า "บทที่ N" เท่านั้น)
1 ภาพใหญ่ · 2 โครงสร้างองค์กรกับระดับข้อมูล · 3 Material Type, Industry Sector, เลขวัสดุ · 4 SAP GUI ที่ต้องคล่อง
5 MM01 ทีละขั้น · 6 Basic Data, Classification, Additional Data · 7 Purchasing · 8 MRP, Forecasting, Work Scheduling · 9 Sales · 10 Plant Data/Storage, Warehouse, Quality · 11 Accounting, Costing · 12 สูตรสำเร็จตาม Material Type
13 MM02 · 14 MM03 และรายงาน · 15 วงจรชีวิตและงานปิดงวด
16 Procure-to-Pay · 17 Inventory Management · 18 FI/CO · 19 PP และ MRP · 20 SD · 21 QM, PM, EWM, Batch, Serial, PS
22 ตารางและความสัมพันธ์ · 23 Customizing · 24 ABAP, BAPI, งานจำนวนมาก · 25 สิทธิ์ · 26 แก้ปัญหา · 27 Data governance · 28 งานเดียวกันบน Fiori
ภาคผนวก A T-code · B พจนานุกรมฟิลด์ · C Movement type · D อภิธานศัพท์ · E แบบฝึกหัด

## ข้อเท็จจริงที่ต้องพูดตรงกันทุกบท
- MM01 ใช้ทั้งสร้างใหม่และ **extend** (เพิ่ม view/plant/sloc) · MM02 แก้ข้อมูลใน view ที่มีอยู่แล้ว · MM03 ดูอย่างเดียว
- Accounting view อยู่ระดับ valuation area (ปกติ = plant) ถ้าไม่มี รับของเข้าสต็อกที่มีมูลค่าไม่ได้
- รหัส maintenance status: K Basic, C Classification, V Sales, E Purchasing, D MRP, P Forecasting, A Work Scheduling, F PRT, L Storage, S Warehouse, Q QM, B Accounting, G Costing, X Plant stock, Z Storage location stock (X, Z ระบบใส่เอง)
- Material number ยาว 18 ตัวใน ECC และขยายได้ถึง 40 ตัวใน S/4HANA (ต้องเปิดใช้)
- `MARD`, `MARC`, `MBEW` ใน S/4HANA ยังมีอยู่ แต่ยอดสต็อก/มูลค่าคำนวณจาก `MATDOC` และ Material Ledger ผ่าน CDS view ที่ทำงานแทน อ่านได้ ห้ามเขียนตรง
- ข้อความ error ใช้ข้อความจริงจาก `tools/sapds.py msag` เสมอ พร้อมเลข เช่น `M3 351`
