# สร้างระบบ AMS ต่อกับ SAP

ภาคลงมือของคู่มือ SAP Asset Accounting (`docs/sap-aa-guide` บทที่ 18 ถึง 25) ตั้งแต่ ABAP กับ OData ไปถึงจอแบบ Fiori และการตรวจนับด้วย QR บนมือถือ สารบัญทั้งเล่มอยู่ใน `tools/CANON.md` วิธีเขียนอยู่ใน `tools/AUTHORING.md` แบบของระบบอยู่ใน `tools/DESIGN.md`

- `content/` ตัวบท แหล่งอ้างอิง และภาพจอ (`shots/`)
- `app/` แอปเล็กของบทที่ 1 รันได้จริง ดู `app/README.md`
- `ams/` ระบบเต็มของบทที่ 2 ถึง 20 รันได้จริง ดู `ams/README.md`
- `tools/` เครื่องมือชุดเดียวกับ skill `sap-handbook` เพิ่ม `check_code.py` ที่เทียบโค้ดในตัวบทกับไฟล์ใน `app/` และ `ams/` กับ `shots.py` ที่ถ่ายภาพจอจากแอป

```bash
cd docs/sap-ams-build/tools && npm ci && node build.js
```

ได้ HTML และ PDF ใน `docs/sap-ams-build/dist`
