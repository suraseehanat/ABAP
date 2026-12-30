# สร้างระบบ AMS ต่อกับ SAP

ภาคลงมือของคู่มือ SAP Asset Accounting (`docs/sap-aa-guide` บทที่ 18 ถึง 25) ตั้งแต่ ABAP กับ OData ไปถึงจอแบบ Fiori และการตรวจนับด้วย QR บนมือถือ ตอนนี้มีบทตัวอย่างหนึ่งบท สารบัญทั้งเล่มอยู่ใน `tools/CANON.md`

- `content/` ตัวบท แหล่งอ้างอิง และภาพจอ (`shots/`)
- `app/` โค้ดที่หนังสือพิมพ์ รันได้จริง ดู `app/README.md`
- `tools/` เครื่องมือชุดเดียวกับ skill `sap-handbook` เพิ่ม `check_code.py` ที่เทียบโค้ดในตัวบทกับไฟล์ใน `app/`

```bash
cd docs/sap-ams-build/tools && npm ci && node build.js
```

ได้ HTML และ PDF ใน `docs/sap-ams-build/dist`
