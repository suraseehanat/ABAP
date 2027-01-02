# โค้ดของหนังสือ อ่าน ไล่ และแก้โปรแกรม Z

โปรแกรม ABAP ทุกตัวในเล่ม พร้อมชุดจำลองที่รันได้นอก SAP ต้องมี Node.js 22 ขึ้นไป

```bash
npm ci
node build.mjs 04
node run.mjs 04 all
```

- `node run.mjs 04` บอกว่าบทนั้นมีอะไรให้รันบ้าง
- `node build.mjs 04 lint` ตรวจ syntax ที่ระดับ ABAP 7.50 รวมจอเลือกข้อมูลด้วย
- `node build.mjs all` กับ `node build.mjs all lint` ทำทุกบท

| ที่ | คืออะไร |
|---|---|
| `base` | โปรแกรมใบขายค้างส่ง ตอนรับมา หลายบทใช้ร่วมกัน |
| `chNN/src` | โปรแกรมของบทนั้นหลังแก้แล้ว สร้างใน SAP ได้ |
| `chNN/steps` | รุ่นก่อนแก้และรุ่นระหว่างทาง |
| `chNN/case.mjs` | มีกี่รุ่น และรันด้วยค่าอะไร |
| `chNN/data.mjs`, `tables.mjs`, `functions.mjs` | ข้อมูลตัวอย่าง ตาราง และ function module จำลองของบทนั้น |
| `sim`, `*.mjs` | ชุดจำลองกลาง ห้ามสร้างใน SAP |

ของจำลองต่างจาก SAP หลายเรื่อง ผลที่ได้จึงใช้ดูตรรกะของโปรแกรม ไม่ใช่หน้าตาหรือความเร็ว

- จอเลือกข้อมูลถูกแปลงเป็นตัวแปร ค่าที่กรอกอยู่ใน `inputs` ของ `case.mjs`
- ALV พิมพ์เป็นข้อความ
- `APPENDING TABLE` คู่กับ `FOR ALL ENTRIES` ล้างตารางปลายทางก่อน ซึ่ง SAP ไม่ทำ
- `MESSAGE` แบบ E ไม่หยุดโปรแกรม ซึ่ง SAP หยุด และ `MESSAGE ... RAISING` ไม่กลายเป็น exception
- `INTO TABLE` ใส่ค่าตามชื่อช่อง ส่วน SAP ใส่ตามลำดับ ช่องที่สลับลำดับกันจึงจับไม่ได้จากการรัน ต้องอ่านด้วยตา
- `AT NEW` กับ `AT END OF` เทียบแค่ช่องที่ระบุ ส่วน SAP เทียบช่องทางซ้ายด้วย และใส่ดอกจันในช่องทางขวา
- `READ TABLE ... BINARY SEARCH` กับตารางที่ไม่ได้เรียงอาจเจอแถวที่ SAP หาไม่เจอ
- `MOVE-CORRESPONDING` ระหว่างตารางที่มี header line คัดลอกทั้งตาราง ส่วน SAP คัดลอกแค่ header line
- ไม่ตรวจชนิดกับความยาวของค่าที่ส่งเข้า function module ใน SAP ถ้าไม่ตรงกันโปรแกรมจะล้ม
- `REFRESH` กับตารางที่มี header line ล้างแค่ header ให้ใช้ `CLEAR: itab, itab[].`
- `WRITE ... TO` ไม่ดูรูปแบบวันที่และทศนิยมของ user
- `SUM` ใน AT END OF, `CALL TRANSACTION` (ไม่เตือน ได้ sy-subrc 4), `SUBMIT` และ `LEAVE LIST-PROCESSING` รันไม่ได้

ชุดจำลองเติมให้สองเรื่องก่อนแปลง คือ `SELECT SINGLE * FROM` กับ `READ TABLE` ที่ไม่มี INTO ซึ่ง SAP ใส่ค่าลง work area ของ TABLES กับ header line ให้เอง

บทที่ 12 มีโฟลเดอร์ไฟล์จำลองในหน่วยความจำ และ `MESSAGE` แบบ E หยุด job จริงในบทนั้น

`node ch08/compare.mjs` เทียบรายการของทุกรุ่นในบทที่ 8 ว่าเหมือนกันทุกบรรทัด

`node ch15/parts.mjs` (หลัง `node build.mjs 15 lint`) บอกว่าตัวตรวจ syntax ฟ้องอะไร เมื่อโปรแกรมไปถึงปลายทางไม่ครบทุกชิ้น
