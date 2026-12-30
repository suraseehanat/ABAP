# แอปตัวอย่างของบทที่ 1: สแกนป้ายหนึ่งใบ แล้วเห็นเครื่องจักร

| โฟลเดอร์ | คืออะไร |
|---|---|
| `abap/src` | โค้ด ABAP ที่ใช้ในระบบ SAP |
| `abap/sim` | ของจำลองสำหรับรันนอก SAP เท่านั้น ห้ามสร้างในระบบ SAP |
| `mock-sap` | SAP จำลอง ตอบ URL แบบ SAP Gateway โดยเรียก ABAP ใน `abap/src` ที่แปลงเป็น JavaScript |
| `server` | เซิร์ฟเวอร์ของ AMS |
| `shared` | กติกาที่จอกับเซิร์ฟเวอร์ใช้ร่วมกัน |
| `web` | จอสแกนกับหน้าเครื่อง |
| `test`, `e2e` | ชุดทดสอบ |

ต้องมี Node.js 22.18 ขึ้นไป

```bash
npm ci
npm run abap:build
npm run build
npm run mock-sap
```

เปิดอีกหน้าต่างหนึ่ง

```bash
AMS_NOW=2027-02-16T09:12:00+07:00 npm start
```

แล้วเปิด http://localhost:8080

## ตรวจ

```bash
npm run typecheck && npm run abap:lint && npm run abap:test && npm test
```

```bash
npm run e2e
```

`npm run e2e` ต้องมี Playwright (`npm i --no-save playwright && npx playwright install chromium`) ถ่ายภาพจอของหนังสือด้วย `npm run e2e -- ../content/shots`

แอปนี้ยังไม่มีล็อกอินและเก็บข้อมูลในหน่วยความจำ ห้ามต่อกับ SAP จริงหรือเปิดออกนอกเครื่องของคุณ
