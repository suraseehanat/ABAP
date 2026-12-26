# งานเดียวกันบน Fiori

บัญชีเปิดเบราว์เซอร์แล้วหาเครื่องเชื่อม 200012-0 เจอในครึ่งนาที นักพัฒนาที่นั่งข้าง ๆ จึงถามว่า ถ้า SAP มีจอเว็บอยู่แล้ว ยังต้องทำ AMS อีกไหม บทนี้ทำงานชุดเดียวกับบทที่ 2 อีกรอบบน **Fiori** ซึ่งเป็นหน้าเว็บที่รวมแอปของ SAP ไว้ แล้วตอบคำถามนั้นท้ายบท เครื่องและตัวเลขเป็นชุดเดิม จึงเปิดเทียบกับจอ SAP GUI ได้ทีละขั้น

แอปในบทนี้เป็นของ S/4HANA on-premise ถ้าระบบของคุณเป็น ECC ข้ามบทนี้ได้

::: note ภาพในบทนี้เชื่อได้แค่ไหน
ชื่อแอปและลำดับขั้นมาจากเอกสารกับสคริปต์ทดสอบของ SAP ส่วนภาพของบางจอหาได้เฉพาะรุ่น public cloud (รุ่นที่ SAP ดูแลระบบให้บนคลาวด์) ชื่อช่องในระบบของคุณจึงอาจต่างไป ใต้ภาพแต่ละภาพบอกว่าส่วนไหนยังยืนยันไม่ได้ ให้ใช้ภาพเพื่อรู้ว่าต้องมองหาชื่ออะไร อย่าใช้จำตำแหน่ง
:::

## สี่ขั้นเดิม เป็นแอปใหม่แค่สองขั้น

เรื่องแรกที่ควรรู้คือ แผ่นชื่อแอป (tile) บนหน้าแรกมีสองแบบ แบบแรกเปิดแอป Fiori คือจอเว็บที่ SAP ทำใหม่ แบบที่สองเปิดจอ SAP GUI ตัวเดิมในเบราว์เซอร์

| ขั้นในบทที่ 2 | T-code | ชื่อบน Fiori | เปิดแล้วเจออะไร |
|---|---|---|---|
| 1 สร้างทะเบียน | `AS01` | Create Asset [@help-9265aa34] | จอเดิมในเบราว์เซอร์ |
| 2 ลง invoice | `F-90` | Post Acquisition (Integrated AP) - Without Purchase Order [@help-f0a16409] | จอเดิมในเบราว์เซอร์ |
| หาเครื่อง แก้ ล็อก ลบ | `AS03` `AS02` `AS05` `AS06` | Display Asset Master Worklist (F1592) [@help-9265aa34] | หาในแอป Fiori ส่วนแก้ ล็อก ลบ เปิดจอเดิม |
| 3 ตรวจมูลค่า | `AW01N` | Manage Fixed Assets (F1684) [@help-10e6d461; @help-6b5e5986] | แอป Fiori |
| 4 ลงค่าเสื่อม | `AFAB` | Schedule Asset Accounting Jobs (F1914) [@help-290e97c2; @help-cbb41a3b] | แอป Fiori |
| รายงานสินทรัพย์ทั้งปี | `S_ALR_87011990` | Asset History Sheet [@help-5fc76b57] | ตารางวิเคราะห์ในเว็บ |

สรุปคือ การหา การดู และการสั่งรันงานมีจอใหม่ ส่วนการสร้างหรือแก้ทะเบียนกับการลงบัญชียังเป็นจอเดิม ตัวเลขในวงเล็บเช่น F1592 คือ **App ID** ใช้บอกทีมสิทธิ์ว่าต้องการแอปไหน เพราะชื่อแอปซ้ำกันได้

::: warn Manage Fixed Assets มีสองแอป ชื่อเหมือนกัน
ใช้ตัวไหนขึ้นกับว่าระบบเปิด Universal Parallel Accounting (UPA) หรือไม่ UPA คือฟังก์ชันที่ให้ระบบคิดและลงบัญชีแยกตามชุดบัญชี (ledger) เปิดแล้วปิดไม่ได้ [@help-9dcffed7] ถ้าไม่ได้เปิด ใช้ F1684 ซึ่งดูสินทรัพย์ทีละตัว ถ้าเปิด ใช้ F3425 ซึ่งสร้าง แก้ และดูมูลค่าได้ในแอปเดียว ส่วน F1684 กับ Display Asset Master Worklist จะใช้ไม่ได้ [@help-10e6d461; @help-16680d56]

ภาพและวิดีโอบนเว็บมักเป็น F3425 ก่อนลอกหน้าตามาออกแบบ ให้ถามทีม SAP ว่าระบบของคุณเปิด UPA หรือไม่ บทนี้ใช้ระบบที่ไม่ได้เปิด
:::

## หน้าแรกของบัญชีสินทรัพย์

เว็บที่รวมแอป Fiori ทั้งหมดเรียกว่า **launchpad** หน้าแรกมีแผ่นไหนบ้างขึ้นกับ role ของผู้ใช้แต่ละคน ตัวอย่างที่ SAP เตรียมให้คือ role ชื่อ Asset Accountant (SAP_BR_AA_ACCOUNTANT) คู่กับ **space** (ชุดของหน้า) ชื่อ Fixed Assets [@help-3c2c6843] บริษัทคัดลอกไปปรับเองได้

```fiori
id: fiori-home
caption: หน้าแรกของบัญชีสินทรัพย์ การจัดกลุ่มแผ่นเป็นของบริษัทตัวอย่าง
app: Home
findN: 1
userN: 2
spaces: [My Home, Fixed Assets, General Ledger]
space: 1
spaceN: 3
body:
  - section: Master Data
    tiles:
      - {t: Create Asset, n: 4}
      - {t: Display Asset Master Worklist}
  - section: Posting and Closing
    tiles:
      - {t: Post Acquisition (Integrated AP), s: Without Purchase Order}
      - {t: Schedule Asset Accounting Jobs}
  - section: Reports
    tiles:
      - {t: Asset Accounting Overview}
      - {t: Asset Balances}
      - {t: Asset History Sheet}
notes:
  - "แว่นขยาย พิมพ์ชื่อแอปที่ไม่มีบนหน้านี้"
  - "เมนูผู้ใช้ มี App Finder ให้ไล่ดูแอปทั้งหมดที่ role ของคุณมี [@help-48a5dbb0]"
  - "ชื่อ space ผู้ดูแลระบบเป็นคนตั้ง"
  - "แผ่นนี้เปิดจอ SAP GUI ตัวเดิม มองจากแผ่นอย่างเดียวแยกไม่ออก"
```

ถ้าหา T-code ไหนไม่เจอเป็นแผ่น เช่น รายการสินทรัพย์ที่ยังไม่มีมูลค่า `S_ALR_87012056` ให้เปิด App Finder แล้วดูแท็บ SAP Menu ซึ่งมี T-code ทั้งระบบ แต่ผู้ดูแลระบบปิดแท็บนี้ได้ [@help-48a5dbb0]

## ขั้นที่ 1 และ 2 จอเดิมในเบราว์เซอร์

Create Asset เปิด `AS01` ตัวเดียวกับใน [](#fig:as01-first) ช่อง แท็บ และข้อความเหมือนเดิมทุกอย่าง เพราะเปลี่ยนแค่หน้าตา ไม่ได้เปลี่ยนการทำงาน [@help-6039e457] ปุ่มและช่องหลัก ๆ ย้ายไปอยู่ตามตารางนี้

| หาอะไร | อยู่ตรงไหนในเบราว์เซอร์ [@help-6039e457] |
|---|---|
| ปุ่ม Save และ Cancel | แถบล่างของจอ |
| ปุ่มย้อนกลับ | แถบบนสุดของ Fiori |
| เมนูและปุ่มที่ใช้ไม่บ่อย | ปุ่ม More |
| ช่องพิมพ์ T-code | ซ่อนอยู่ เปิดได้ที่ More > GUI Actions and Settings > Show OK Code Field |

การลง invoice ก็เช่นกัน แผ่น Post Acquisition เปิดจอ `F-90` [@help-f0a16409] ชุดที่เริ่มจาก [](#fig:f90-head) ส่วนแอป Fiori ชื่อ Manage Supplier Invoices (F0859) ใช้ลง invoice ผู้ขายได้ แต่ในรุ่น on-premise ลงให้สินทรัพย์โดยตรงไม่ได้ ถ้าจะลงผ่านจอ invoice ต้องใช้ Create Supplier Invoice - Advanced ซึ่งก็คือ `MIRO` [@help-c7c55da4]

จอเดิมในเบราว์เซอร์ไม่รองรับอุปกรณ์พกพา [@help-6039e457] อย่าวางแผนให้คนหน้างานเปิด Create Asset จากโทรศัพท์

## หาเครื่องใน Display Asset Master Worklist

แอปนี้ใช้แทนการเปิดดูทะเบียนทีละเลขด้วย `AS03` ใส่ตัวกรอง กด Go แล้วได้รายการสินทรัพย์พร้อมแถบสถานะด้านบน

```fiori
id: fiori-worklist
caption: หาเครื่องเชื่อมจากรายการสินทรัพย์ คอลัมน์ ช่อง All และหน้าตาของแถบสถานะเป็นค่าสมมติ
app: Asset Master Worklist
variant: {t: Standard}
filters:
  - {l: Company Code, v: "1000", vh: true, w: 7}
  - {l: Asset Class, v: "2000", vh: true, w: 7}
  - {l: Asset, v: "", vh: true, w: 14, n: 1}
  - {l: Subnumber, v: "", vh: true, w: 7}
tabs: [All, Incomplete, In Process, {t: Capitalized, n: 2}, Retired]
active: 3
body:
  - table:
      title: "Assets (6)"
      actions: [{icon: gear, n: 3}]
      nav: true
      cols: [{h: Asset, w: 14}, {h: Subnumber, w: 11}, {h: Description, w: 34}, {h: Asset Class, w: 20}, {h: Cost Center, w: 14}]
      rows:
        - [{v: "200005", link: true}, "0", MIG welding set, Machinery (2000), "1010"]
        - [{v: "200006", link: true}, "0", Drill press, Machinery (2000), "1010"]
        - [{v: "200007", link: true}, "0", Hydraulic press 60 T, Machinery (2000), "1010"]
        - [{v: "200008", link: true}, "0", Shearing machine 3 m, Machinery (2000), "1010"]
        - [{v: "200009", link: true}, "0", Press brake 100 T, Machinery (2000), "1010"]
        - {c: [{v: "200012", link: true, n: 4}, "0", Spot welding machine 35 kVA, Machinery (2000), "1010"], n: 5}
notes:
  - "ใส่เลขถ้ารู้อยู่แล้ว ตัวกรองสี่ช่องนี้มาจากเอกสารของ SAP [@help-c2da182f; @help-16680d56]"
  - "กดเพื่อดูเฉพาะสถานะนั้น [@help-16680d56] ในภาพเลือก Capitalized"
  - "เลือกคอลัมน์ที่จะแสดง รวมถึงช่องที่บริษัทเพิ่มเอง"
  - "กดเลขสินทรัพย์ มีรายการให้เลือกว่าจะทำอะไรต่อ"
  - "กดลูกศรเพื่อเปิด Manage Fixed Assets [@help-10e6d461]"
```

รายการนี้มีแต่ข้อมูลทะเบียน ถ้าอยากเห็นมูลค่าต้องกดเข้าไปทีละตัว หรือใช้แอปรายงานแบบใน [](#fig:fiori-history) งานที่สั่งต่อจากเลขสินทรัพย์ได้มีดังนี้

| อยากทำอะไร | กดอะไร | เกิดอะไรขึ้น |
|---|---|---|
| แก้ทะเบียน | เปิดสินทรัพย์แล้วกด Edit | เปิดจอ Change Asset ซึ่งคือ `AS02` ตัวเดิม [@help-5fcc35c6] |
| ล็อกไม่ให้รับมูลค่าเพิ่ม | Block Asset | ติ๊ก Locked to Acquisition แล้วบันทึก [@help-7be37b9b] |
| ลบ | Delete Asset | เลือก Physically Delete Asset ลบได้เฉพาะตัวที่ยังไม่มีมูลค่า และช่อง Capitalized on ต้องว่าง [@help-5c38fd66] |
| หาคำสั่งไม่เจอ | More Links | ติ๊กคำสั่งที่อยากให้ขึ้นประจำ แล้วกด OK [@help-7be37b9b] |

แถบสถานะนี้น่าลอกไปใช้ใน AMS เพราะผู้ใช้เห็นงานค้างโดยไม่ต้องตั้งตัวกรองเอง แต่อย่าลอกความหมาย เอกสารของ SAP บอกแค่ชื่อสถานะ ไม่ได้บอกว่า In Process นับจากอะไร ให้ใช้เงื่อนไขในตารางสถานะท้ายบทที่ 2 ซึ่งตรวจจากฟิลด์ได้

## ขั้นที่ 3 ดูมูลค่าใน Manage Fixed Assets

แอปนี้รวมข้อมูลของสินทรัพย์หนึ่งตัวไว้หน้าเดียว ทั้งทะเบียน มูลค่าทุก depreciation area เอกสารบัญชี ไฟล์แนบ และบันทึก [@help-10e6d461] เปิดจากลูกศรในรายการเมื่อครู่ หรือกดต่อมาจากแอปรายงาน

```fiori
id: fiori-asset
caption: กราฟตลอดอายุของเครื่อง 200012-0 แท็บอื่นของแอปไม่ได้วาด เพราะยืนยันชื่อได้แค่สามแท็บนี้
app: Manage Fixed Assets
header:
  title: Spot welding machine 35 kVA
  sub: 200012-0
  image: true
  actions: [{t: Edit, n: 1}]
  facts: [{l: Company Code, v: "1000"}, {l: Asset Class, v: Machinery (2000)}, {l: Net Book Value, v: "1,180,000.00 THB", n: 2}]
tabs: [{t: Compare Values, n: 3}, Life Cycle, {t: Attachments, n: 4}]
active: 1
body:
  - section: Life Cycle
    chart: {title: "Net Book Value (THB)", points: [["2026", 1180000], ["2027", 940000], ["2028", 700000], ["2029", 460000], ["2030", 220000], ["2031", 0]], curve: true}
notes:
  - "เปิดจอ `AS02` เพื่อแก้ทะเบียน"
  - "มูลค่าสุทธิ ภาพใส่ค่าตามแผนของ area 01 ณ สิ้นปี 2026 จาก [](#fig:aw01n-plan) เอกสารไม่ได้บอกว่าช่องนี้เป็นแผนหรือยอดที่ลงแล้ว ให้เทียบกับ `AW01N` ในระบบของคุณ"
  - "เลือกหลายปีหรือหลาย area มาเทียบกัน"
  - "แนบไฟล์กับสินทรัพย์ เช่น ใบรับมอบ"
```

ตัวเลขทุกจุดในกราฟมาจากตารางแผนรายปีในขั้นที่ 3 ของบทที่ 2 ไม่ใช่ยอดที่ลงบัญชีแล้ว

## ขั้นที่ 4 ลงค่าเสื่อมด้วย Schedule Asset Accounting Jobs

SAP ให้ใช้ `AFAB` หรือแอปนี้ก็ได้ [@help-290e97c2] แอปไม่ได้คิดค่าเสื่อมเอง แค่สั่งให้ระบบรันเบื้องหลัง สิ่งที่สั่งไว้แต่ละครั้งเรียกว่า **job** สร้างจากแบบสำเร็จที่เรียกว่า **job template**

1. เปิดแอปแล้วกด Create
2. Job Template เลือก Depreciation Posting Run ตั้ง Job Name ให้รู้ว่าเป็นรอบทดสอบ แล้วกด Step 2
3. ติ๊ก Start Immediately เพื่อรันทันที แล้วกด Step 3
4. ใส่ค่าตามภาพ แล้วกด Schedule [@help-cbb41a3b]

```fiori
id: fiori-job
caption: ขั้นสุดท้ายของการตั้ง job รอบทดสอบเฉพาะเครื่อง 200012 ช่องตามรุ่น public cloud ชื่อกลุ่มตามจอ AFAB
app: "New Job: Depreciation Posting Run"
header: {title: Depreciation Posting Run}
tabs: [1 Template Selection, 2 Scheduling Options, 3 Parameters]
active: 2
body:
  - section: Posting Parameters
    cols: 4
    form:
      - {l: Company Code, v: "1000", vh: true, req: true, w: 8}
      - {l: Fiscal Year, v: "2026", req: true, w: 8}
      - {l: Posting Period, v: "012", req: true, w: 8, n: 1}
      - {l: Ledger, v: "", vh: true, w: 8}
  - section: Test Run Parameters
    cols: 4
    form:
      - {l: Test Run, cb: true, n: 2}
      - {l: Asset, v: "200012", vh: true, w: 12, n: 3}
      - {l: Subnumber, v: "", vh: true, w: 8}
  - section: Output Options
    cols: 4
    form:
      - {l: No Output Log, rb: false}
      - {l: Totals Log, rb: false}
      - {l: Detailed Log, rb: true, n: 4}
footer: {buttons: [{t: Schedule, e: true, n: 5}, Check, Template, Cancel]}
notes:
  - "งวดบัญชี ใส่สามหลัก"
  - "ติ๊กไว้คือทดสอบ ไม่ลงบัญชี"
  - "จำกัดเฉพาะเครื่องเดียวได้ในรอบทดสอบ รอบจริงให้เว้นว่าง"
  - "แสดงทีละสินทรัพย์ ส่วน Totals Log แสดงแค่ยอดรวม"
  - "ส่ง job เข้าคิว"
```

ช่อง Ledger ไม่บังคับ รุ่น on-premise อาจใช้ชื่อ Accounting Principle เหมือนจอ `AFAB` ใน [](#fig:afab)

ถ้าผลของรอบทดสอบถูกต้อง ให้ตั้ง job อีกตัวสำหรับรอบจริง เอาเครื่องหมายที่ Test Run ออก เว้นช่อง Asset ว่าง แล้วกด Schedule รอบนี้ลงบัญชีทั้งบริษัท

```fiori
id: fiori-joblist
caption: รายการ job หลังสั่งรันสองรอบ วาดตามแอปตั้งเวลาตัวอื่นที่ใช้หน้าตาแบบเดียวกัน
app: Schedule Asset Accounting Jobs
variant: {t: Standard}
filters:
  - {l: Status, v: "", sel: true, w: 12}
  - {l: Date From-To, v: Today -1 / +1 Days, date: true, req: true, w: 20, n: 1}
  - {l: Job Template Name, v: "", vh: true, w: 18}
body:
  - table:
      title: "Jobs (2)"
      actions: [{t: Create, e: true}, Copy, Details, Cancel, {icon: gear}]
      nav: true
      cols: [{h: Status, w: 13}, {h: Log, w: 8, n: 2}, {h: Results, w: 11, n: 3}, {h: Job Name, w: 30}, {h: Planned Start, w: 19}, {h: Created By, w: 12}]
      rows:
        - [{v: In Process, n: 4}, "", "", Depreciation Posting Run, "31.12.2026, 17:20", AAUSER01]
        - [{v: Finished, k: S, n: 5}, {v: i, k: I}, {v: "≡", link: true}, Depreciation Posting Run Test, "31.12.2026, 17:05", AAUSER01]
notes:
  - "เปิดมาตารางยังว่าง กด Go แล้วเห็นแค่ job ใกล้วันนี้ ดู job เก่าให้ขยายช่วงวัน"
  - "ข้อความระหว่างรัน ถ้าเป็นสีแดงคือมี error"
  - "ผลของรอบนั้น กดไอคอนแล้วได้รายงานแบบเดิม ไม่ใช่ตาราง Fiori"
  - "กำลังรัน กด Go เพื่ออ่านสถานะใหม่"
  - "รันจบแล้ว ยังไม่ได้แปลว่าสำเร็จ"
```

::: warn Finished แปลว่ารันจบ ไม่ได้แปลว่าลงบัญชีครบ
เปิดคอลัมน์ Log หรือ Results แล้วต้องเห็น Documents Posted Successfully [@help-970ed253]

AMS ที่อ่าน CURRENT_NBV ตามบทที่ 2 ไม่ต้องรอรอบนี้ เพราะช่องนั้นเป็นแผนสิ้นปีอยู่แล้ว ถ้าต้องแสดงยอดที่ลงแล้ว ต้องอ่านจากที่อื่น หลังบัญชียืนยันว่าลงครบ (บทที่ 15 และ 21)
:::

ตามค่าตั้งต้น ผลของ job ดูได้เฉพาะคนที่ตั้ง job นั้น [@help-19821cfa] และ job ที่รันครั้งเดียวถูกลบหลัง 14 วัน [@help-a98358cf] ถ้าผู้ตรวจสอบต้องการหลักฐาน ให้บันทึกผลเก็บไว้เอง

## เลขไหนคือแผน เลขไหนลงแล้ว

ตอนเย็นวันที่ 31 ธันวาคม ก่อนรันค่าเสื่อม คนสองคนดูเครื่องเดียวกันจากคนละแอป คนหนึ่งเห็นมูลค่าสุทธิ 1,180,000 อีกคนเห็น 1,200,000 ไม่มีใครผิด Asset History Sheet กับ Asset Balances เลือกได้ว่าจะแสดงแผนหรือยอดที่ลงแล้ว ด้วยช่องชื่อ **Key Figure Group**

```fiori
id: fiori-history
caption: Asset History Sheet ก่อนรันค่าเสื่อม วาดแค่บางคอลัมน์ ชื่อสองคอลัมน์ขวาสุดมาจากรุ่น public cloud
app: Asset History Sheet
variant: {t: Standard}
filters:
  - {l: Key Figure Group, v: AHS, vh: true, req: true, w: 8, n: 1}
  - {l: Company Code, v: "1000", vh: true, req: true, w: 7}
  - {l: Ledger, v: 0L, vh: true, req: true, w: 6}
  - {l: Depreciation Area, v: "01", vh: true, req: true, w: 6}
  - {l: Fisc. Year of Ledger, v: "2026", vh: true, req: true, w: 7}
  - {l: To Period, v: "012", vh: true, req: true, w: 6}
  - {l: Currency Type, v: "10", vh: true, req: true, w: 6}
  - {l: Fixed Asset, v: "200012", vh: true, w: 10, n: 2}
filterActions: [Adapt Filters (8), {t: Go, e: true}]
tabs: [Data Analysis, Graphical Display, Query Information]
active: 0
body:
  - table:
      actions: [Filter, Sort, Drilldown, Measures, Totals, Navigate To, {icon: sheet, n: 3}]
      cols: [{h: Account Determ., w: 18}, {h: Asset Class, w: 10}, {h: "Acquisition, Current Year", r: true, w: 17}, {h: APC at Reporting Date, r: true, w: 17}, {h: "Depreciation, Current Year", r: true, w: 17}, {h: Net Book Value at Reporting Date, r: true, w: 19}]
      rows:
        - [20000 Machinery, "2000", "1,200,000.00 THB", "1,200,000.00 THB", {v: 0.00 THB, n: 4}, "1,200,000.00 THB"]
notes:
  - "**AHS** คือยอดที่ลงบัญชีแล้ว **AHS_PLAN** คือแผน [@help-5fc76b57]"
  - "ไม่ใช่ตัวกรองตั้งต้น ต้องเพิ่มเองที่ Adapt Filters"
  - "ส่งออกเป็น Excel [@help-5fc76b57]"
  - "ยังไม่ได้รันงวด 12 จึงเป็นศูนย์"
```

มูลค่าสุทธิของเครื่องนี้ในแต่ละแอปเป็นดังนี้

| แอปและ Key Figure Group | แสดงอะไร | ก่อนรันงวด 12 | หลังรัน |
|---|---|---:|---:|
| Asset History Sheet AHS | ลงแล้ว | 1,200,000 | 1,180,000 |
| Asset History Sheet AHS_PLAN | แผน | 1,180,000 | 1,180,000 |
| Asset Balances ABS_POSTED | ลงแล้ว [@help-982e6a57] | 1,200,000 | 1,180,000 |
| Asset Balances ABS_DEF | แผน [@help-982e6a57] | 1,180,000 | 1,180,000 |

หลังรันเท่ากันทั้งสี่บรรทัด เพราะงวด 12 เป็นงวดสุดท้ายของปี เดือนอื่นถ้า To Period ยังเป็น 012 แผนจะต่ำกว่ายอดที่ลงแล้ว เช่น หลังรันมิถุนายน 2027 แผนคือ 940,000 ลงแล้วคือ 1,060,000

แอปอื่นที่ใช้ประจำ

- **Asset Transactions** รายการที่ลงจริง เช่น ซื้อ ขาย โอน ใช้ไล่ตรวจรายวัน [@help-86eac507] ตอนเปิดแอปจะยังไม่เห็นค่าเสื่อมที่ลงแล้ว ต้องเลือก view ชื่อ Posted Depreciations เอง [@help-8ea984c0]
- **Depreciation Lists** ค่าเสื่อมแยกตามประเภท เช่น ปกติหรือพิเศษ ใช้ประกอบงบกำไรขาดทุน [@help-a717a352]
- **Asset Accounting Overview** หน้ารวมเป็นการ์ดตัวเลข การ์ด Asset Balances เป็นมูลค่าตามแผน อย่าใช้ยืนยันว่าค่าเสื่อมลงแล้ว [@help-f5c29a90]

## มี Fiori แล้ว ยังต้องทำ AMS ไหม

ต้องทำ แต่ทำน้อยลง Fiori เก่งเรื่องบัญชีบนโต๊ะทำงาน ยังไม่ครอบคลุมงานที่เดินไปหาของจริง

| ผู้ใช้อยากทำ | SAP มีแล้ว | AMS ทำอะไร |
|---|---|---|
| ดูมูลค่า ค่าเสื่อม เอกสารบัญชี หรือส่งยอดออก Excel | Manage Fixed Assets, Asset Balances, Asset History Sheet | แสดงยอดหลักแบบอ่านอย่างเดียวตามบทที่ 2 รายละเอียดให้กดปุ่ม "เปิดใน SAP" |
| สร้างทะเบียน ลง invoice ลงค่าเสื่อม | จอในขั้นที่ 1, 2 และ 4 | ไม่ทำ บัญชีทำใน SAP |
| ย้ายที่ เปลี่ยนผู้ถือครอง ตัดออก | `AS02` กับจอลงบัญชีเดิม | เก็บใบส่งมอบ คำขอ และการอนุมัติ แล้วส่งต่อตามตารางเจ้าของข้อมูลในบทที่ 2 |
| ดูว่าใครแก้ทะเบียน | รายงาน `S_ALR_87012037` [@help-1e00df15] | เก็บประวัติฝั่ง AMS กับค่าที่รอบอ่านเจอว่าเปลี่ยน (บทที่ 21) ส่วนชื่อคนแก้ใน SAP ดูจากรายงานนี้ |
| แนบใบรับมอบ | Manage Fixed Assets แนบไฟล์ได้ | เก็บที่ AMS ที่เดียว ถามบัญชีก่อนว่าแนบใน SAP อยู่แล้วไหม |
| เก็บวันหมดประกันของเครื่อง | เพิ่มช่องเองได้ แต่ระบบไม่ตรวจค่าให้ [@help-2f91017b] | เก็บที่ AMS และเตือนก่อนหมด |
| เดินนับ สแกนป้าย ปิดรอบนับ | ไม่มีฟังก์ชันเฉพาะ [@help-8f40de53] | งานหลักของ AMS |
| ใช้บนโทรศัพท์ | Asset Transactions กับ Depreciation Lists เลิกรองรับตั้งแต่รุ่น 2023 [@help-c24de321] | ทำจอของคนหน้างานกับจออนุมัติให้ใช้บนโทรศัพท์ (รายชื่อจออยู่บทที่ 24) |

### ปุ่ม "เปิดใน SAP" ในหน้าจอ AMS

Fiori เปิดจากลิงก์ตรงได้ ส่วนหลังเครื่องหมาย # เรียกว่า **intent** มี semantic object (ของชนิดไหน) action (ทำอะไร) และ parameter (ตัวไหน) [@help-bd8ae3d3; @help-408da1dc]

```
https://<server>:<port>/sap/bc/ui2/flp?sap-client=100#<semantic object>-<action>?<parameter>=<ค่า>
```

- ชื่อ semantic object กับ action ดูได้ใน SAP Fiori Apps Reference Library ที่ Implementation Information > Configuration > Target Mapping [@help-3a0b00bc] ให้ทีม SAP ยืนยันกับระบบของคุณ แล้วเก็บลิงก์เป็นค่าตั้งของ AMS ไม่ฝังในโค้ด
- ส่งให้ครบทั้ง company code เลขสินทรัพย์ และเลขย่อย ระวังสลับกัน `MasterFixedAsset` คือเลขสินทรัพย์ (บนจอชื่อ Fixed Asset) ส่วน `FixedAsset` คือเลขย่อย [@help-98a0b7ae] แอปรับสองชื่อนี้ในลิงก์ไหม และต้องเติมศูนย์ข้างหน้าหรือไม่ ให้ลองในระบบทดสอบก่อน
- เปิดในแท็บใหม่ ไม่ใส่ใน iframe เพราะ launchpad ไม่ยอมให้เว็บอื่นฝัง เว้นแต่ทีม SAP เพิ่มโดเมนของ AMS ในรายการที่อนุญาต [@help-638a3fd6]
- คนที่กดยังต้องมี user และสิทธิ์ใน SAP เพราะลิงก์ไม่ได้ให้สิทธิ์เพิ่ม

::: dev อย่าเรียก OData ที่อยู่หลังจอ Fiori
OData คือ API แบบ REST ที่แอป Fiori ใช้คุยกับ SAP เปิด DevTools แล้วเห็นได้ แต่ไม่ได้แปลว่า AMS เรียกได้ นโยบาย API ของ SAP มีข้อห้ามสองข้อที่กระทบ AMS [@sap-api-policy]

- เรียก API ที่ SAP ไม่ได้ประกาศไว้บน SAP Business Accelerator Hub หรือในเอกสาร ซึ่ง SAP เปลี่ยนหรือถอดออกได้โดยไม่แจ้ง ข้อนี้ยกเว้น interface ที่บริษัทเขียนเองด้วย ABAP ในระบบ on-premise
- ดึงข้อมูลออกอย่างเป็นระบบหรือครั้งละมาก ๆ นอกช่องทางที่ SAP รับรอง ก่อนออกแบบให้ AMS ดึงทะเบียนทั้งหมดทุกคืน ให้คุยกับทีม SAP

API ของ Asset Accounting ที่ SAP ประกาศไว้แบบ SOAP และ OData ใช้ได้เฉพาะระบบที่เปิด UPA ถ้าไม่ได้เปิด SAP ให้ใช้ BAPI [@help-560ade3e] ตามบทที่ 2 หรือใช้บริการที่ทีม ABAP ทำให้ (บทที่ 21 และ 22)
:::

::: check ก่อนใช้จอ Fiori เป็นต้นแบบของ AMS
- รู้แล้วว่าระบบเปิด UPA หรือไม่ และ Manage Fixed Assets เป็นตัวไหน
- ทุกตัวเลขบนจอบอกว่าเป็นแผนหรือลงแล้ว และเป็นของ area ไหน
- ปุ่ม "เปิดใน SAP" ลองกับผู้ใช้ที่ไม่มีสิทธิ์แล้ว และ AMS บอกไว้ข้างปุ่มว่าขอสิทธิ์ที่ใคร
- จอที่คนหน้างานใช้ ลองบนโทรศัพท์จริงแล้ว
:::
