# โค้ดของหนังสือ อ่าน ไล่ และแก้โปรแกรม Z

| โฟลเดอร์ | คืออะไร |
|---|---|
| `src` | โปรแกรม ZFIR_CREDIT_MEMO ของบทที่ 4 หลังแก้แล้ว กับ ZFIR_CM_CROSS_YEAR ที่ใช้หาใบที่ออกผิดไปแล้ว |
| `steps/1-before` | include _F01 ตอนรับมา มีจุดผิดของบทที่ 4 |
| `steps/2-moved` | include _F01 หลังย้ายส่วนค้นหาออกมาเป็น FORM แต่ยังไม่แก้ |
| `sim` | ของจำลองสำหรับรันนอก SAP เท่านั้น ห้ามสร้างในระบบ SAP |

ต้องมี Node.js 22 ขึ้นไป

```bash
npm ci
npm run build
```

- `npm run list` รายการก่อนและหลังแก้
- `npm run test` unit test ก่อนและหลังแก้
- `npm run cross` ใบลดหนี้ที่อ้างใบแจ้งหนี้ของปีอื่น
- `npm run trace` สิ่งที่ READ TABLE ได้รับและตอบ ในรุ่นที่ยังผิด
- `npm run lint` ตรวจ syntax ของ `src` ที่ระดับ ABAP 7.50

ตัวแปลง ABAP เป็น JavaScript ทำงานต่างจาก SAP สองเรื่อง จึงเขียนเลี่ยงไว้

- รันจอเลือกข้อมูลไม่ได้ `sim/zsim_credit_memo.prog.abap` จึงแทนโปรแกรมหลักกับ include _SEL ส่วน _TOP, _F01 และ _T99 รันตัวจริง
- `APPENDING TABLE` คู่กับ `FOR ALL ENTRIES` ล้างตารางปลายทางก่อน ซึ่ง SAP ไม่ทำ โปรแกรมจึงอ่านลง GT_CLEARED แล้ว `APPEND LINES OF`

ALV ในที่นี้พิมพ์เป็นข้อความ จอจริงต้องดูใน SAP
