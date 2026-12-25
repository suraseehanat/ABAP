# บททดลอง SAP QM

บทเดียว ใช้ทดสอบว่าวิธีเขียนและเครื่องมือของคู่มือ SAP MM (branch `claude/confident-mccarthy-fzt3by`, โฟลเดอร์ `docs/sap-mm-bible`) ใช้กับโมดูลอื่นได้หรือไม่ ก่อนตัดสินใจทำเป็น Skill

- `content/01-incoming-inspection.md` ตัวบท
- `content/sources/01.yaml` แหล่งอ้างอิง
- `tools/CANON.md` ข้อมูลตัวอย่างที่ห้ามเปลี่ยน
- `tools/` สำเนาเครื่องมือของคู่มือ MM พร้อมจุดที่แก้ด้านล่าง

## สร้างไฟล์

```bash
cd docs/sap-qm-trial/tools && npm ci && node build.js
```

ได้ HTML และ PDF ใน `docs/sap-qm-trial/dist` ตรวจข้อเท็จจริงด้วย `python3 check_facts.py 01` และตรวจหน้าตาด้วย `node check_layout.js ../dist/index.html`

## สิ่งที่ต้องแก้ในเครื่องมือเมื่อใช้กับโมดูลอื่น

| ไฟล์ | เดิม | แก้เป็น |
|---|---|---|
| `check_facts.py` | ตรวจเฉพาะ message class ที่เล่ม MM ใช้ ข้าม `QE`, `QV` โดยไม่บอก และไม่เทียบข้อความที่ตามหลังเครื่องหมาย backtick | ตรวจทุก class และเทียบข้อความทั้งในเครื่องหมายคำพูดและในตาราง |
| `sapds.py` | การเชื่อมต่อหลุดครั้งเดียวทำให้การตรวจล้มทั้งชุด และ error ชั่วคราวของเว็บถูกจำไว้ว่าไม่มีข้อมูล | ลองซ้ำ แล้วรายงานว่า NOT CHECKED |
| `make_terms.py` | ล้มแบบเดียวกัน และถามเว็บซ้ำเกินจำเป็น | ทำต่อได้ และถามน้อยลง |
| `build.js` | เตือนเลขข้อความที่ไม่รู้จักเฉพาะ class ที่ขึ้นต้นด้วย M | เตือนทุก class |
| `book.css`, `build.js` | ชื่อเล่ม MM ฝังอยู่ที่ท้ายหน้าสารบัญของ PDF | อ่านจาก `footer` ใน `book.yaml` |
| `build.js` | `--out` แบบ relative path ทำให้สร้าง PDF ไม่ได้ | รับได้ทั้งสองแบบ |
| `check_layout.js` | ไม่เห็นป้ายบนเส้นที่ทับกัน | แจ้งเตือน |
| `package.json` | มี `mermaid` ที่ไม่ได้ใช้ | เอาออก |
