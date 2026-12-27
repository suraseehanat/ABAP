# งานเดียวกันบน Fiori

ทุกบทที่ผ่านมาทำงานบน SAP GUI บทนี้ทำงานชุดเดิมอีกรอบบน Fiori ซึ่งเป็นจอที่เปิดในเบราว์เซอร์ ตั้งแต่สร้าง RM-STEEL-001 เพิ่ม plant เปิด PO รับของ ดูสต็อก จนถึงดูผล MRP ตัวเลขและเลขเอกสารเป็นชุดเดียวกับบทก่อน จึงเปิดเทียบกับภาพของ SAP GUI ได้ทีละรูป

แอปในบทนี้เป็นของ S/4HANA ถ้าระบบของคุณเป็น ECC หรือ S/4HANA Finance 1605 ข้ามบทนี้ได้ แอปที่มากับ 1605 เป็นของงานบัญชี

::: note ภาพในบทนี้เชื่อได้แค่ไหน
ชื่อช่อง แท็บ และปุ่มมาจากเอกสารกับสคริปต์ทดสอบของ SAP บางส่วนเป็นฉบับของ S/4HANA Cloud Public Edition (บทนี้เรียกสั้น ๆ ว่ารุ่น cloud เช่น cloud 2608) จึงอาจสะกดต่างจากเครื่องคุณ เอกสารไม่ได้บอกลำดับของช่อง ตำแหน่งปุ่ม และคอลัมน์ที่แสดงตั้งแต่แรก ส่วนนี้วาดตามแบบทั่วไปของ Fiori ให้ใช้ภาพเพื่อรู้ว่าต้องมองหาชื่ออะไร อย่าใช้จำตำแหน่ง

สีในภาพเป็นธีม Horizon ซึ่งเป็นค่าตั้งต้นตั้งแต่ S/4HANA 2022 ส่วนรุ่น 2020 และ 2021 ใช้ธีม Quartz [@help-fc5e80b7]
:::

## จาก T-code มาเป็นแอป

ข้อมูลและตารางเป็นชุดเดิม ที่เปลี่ยนคือวิธีเปิดงานและวิธีบันทึก

| เรื่อง | SAP GUI | Fiori |
|---|---|---|
| เปิดงาน | พิมพ์ T-code | กดแผ่นชื่อแอป (tile) หรือค้นด้วยชื่อแอป |
| สร้าง แก้ ดู | `MM01`, `MM02`, `MM03` แยกกัน | แอปเดียว เปิดมาเป็นโหมดดู กด Edit เมื่อจะแก้ |
| เลือก view และ org. level | เลือกก่อนเข้าจอข้อมูล | ไม่มีสองจอนี้ Product Type เป็นตัวกำหนดช่องที่เห็น [@help-04838757] ส่วน plant เพิ่มเป็นแถวในตาราง Plants |
| สั่งค้นหา | F8 | ปุ่ม Go |
| หยุดกลางทาง | ปิดจอแล้วสิ่งที่พิมพ์หาย | แอปวัสดุกับแอป PO เก็บเป็นร่าง (draft) ให้เอง [@help-04838757; @help-ecc31656] แอปรับของไม่เก็บ ถ้ากลับไปหน้าแรก สิ่งที่กรอกจะหาย [@help-0c199d41] |
| บันทึก | กด Save ครั้งเดียว | หน้าย่อยกด Apply แล้วกลับมากด Save ที่หน้าหลัก |
| ข้อความเตือน (warning) | ขึ้นที่แถบล่างของจอ | แอปวัสดุไม่แสดง warning ที่บริษัทตั้งไว้ใน customizing ขั้น System Messages ต้องตั้งเป็น error จึงจะเห็น [@help-aac6f101] |
| ชื่อช่องเลขวัสดุ | Material | แอปวัสดุใช้คำว่า Product ส่วนแอปจัดซื้อ รับของ สต็อก และ MRP ยังใช้ Material |

งานในเล่มนี้ทำที่แอปไหน ดูจากตารางนี้ ส่วน T-code ตัวอื่นที่ใช้ประจำวันอยู่ในภาคผนวก A พร้อม App ID ซึ่งเป็นรหัสของแอป เช่น F1602 เท่าที่เอกสารของ SAP ระบุ

| งาน | T-code | แอป | ดูที่ |
|---|---|---|---|
| สร้าง RM-STEEL-001 | `MM01` | Manage Product Master Data | [](#fig:fiori-create), [](#fig:fiori-product) |
| เพิ่ม plant 1100 | `MM01` | แอปเดียวกัน | [](#fig:fiori-plants), [](#fig:fiori-plant) |
| แก้และดูวัสดุ | `MM02`, `MM03` | แอปเดียวกัน | [](#fig:fiori-list) |
| เปิด PO 4500001234 | `ME21N` | Manage Purchase Orders | [](#fig:fiori-po) |
| รับเหล็ก 500 KG | `MIGO` | Post Goods Receipt for Purchasing Document | [](#fig:fiori-gr) |
| ดูว่ามีของเท่าไร | `MMBE` | Stock - Single Material | [](#fig:fiori-stock) |
| ดูว่าวันไหนของขาด | `MD07`, `MD04` | Monitor Material Coverage - Net Segments และ Manage Material Coverage | [](#fig:fiori-monitor), [](#fig:fiori-manage) |

## หน้าแรกที่เรียกว่า launchpad

เปิด Fiori ได้จากลิงก์ที่ทีม IT ให้มา หรือพิมพ์ `/n/UI2/FLP` ในช่องคำสั่งของ SAP GUI [@help-33546864] แล้วเบราว์เซอร์จะเปิดหน้าแรกขึ้นมา T-code ตัวนี้ชื่อ `/UI2/FLP` [@help-f7d17065] ชื่อที่ขึ้นต้นด้วย / ต้องมี `/n` หรือ `/o` นำหน้าเสมอ แม้อยู่ที่หน้า Easy Access

```fiori
id: fiori-home
caption: หน้าแรกของ Fiori ในภาพเป็น space ที่บริษัทตัวอย่างจัดเอง โดยรวมแอปของงานวัสดุไว้หน้าเดียว
app: Home
homeN: 1
findN: 2
bellN: 3
userN: 4
spaces: [My Home, Materials Management, Purchasing, Inventory Processing]
space: 1
spaceN: 5
body:
  - section: Product Master
    tiles:
      - {t: Manage Product Master Data, n: 6}
      - {t: Product List}
      - {t: Create Material, s: MM01, n: 7}
  - section: Purchasing and Stock
    tiles:
      - {t: Manage Purchase Orders}
      - {t: Post Goods Receipt for Purchasing Document}
      - {t: Stock - Single Material}
  - section: Planning
    tiles:
      - {t: Monitor Material Coverage - Net Segments, num: 1, n: 8}
      - {t: Monitor Stock / Requirements List}
notes:
  - "โลโก้ของบริษัทอยู่ตรงนี้ กดเพื่อกลับหน้าแรกจากทุกแอป [@help-1fcec711]"
  - "แว่นขยาย กดแล้วพิมพ์ชื่อแอปที่ไม่มีบนหน้านี้ ในรุ่น 2025 จอกว้างจะเห็นเป็นช่องให้พิมพ์เลย [@help-1fcec711]"
  - "กระดิ่งแจ้งเตือน ถ้ามีเรื่องใหม่จะมีตัวเลขบอกจำนวน [@help-1fcec711]"
  - "เมนูผู้ใช้ ในนี้มี Settings (ตั้งค่าส่วนตัว), App Finder และ Sign Out"
  - "**Space** คือชุดของหน้า (page) ที่ผูกมากับ role [@help-f78a65b9] ผู้ดูแลระบบเป็นคนตั้งชื่อ space แต่ละบริษัทจึงไม่เหมือนกัน"
  - "**Tile** กดหนึ่งครั้งเพื่อเปิดแอป"
  - "T-code ของ SAP GUI วางเป็น tile ได้เหมือนกัน"
  - "tile บางแผ่นมีตัวเลข ตามค่าตั้งต้นระบบอ่านตัวเลขครั้งเดียวตอนโหลดหน้า [@help-c62cc3ba] ถ้าต้องการยอดล่าสุดให้โหลดหน้าใหม่"
```

หน้าแรกไม่ได้แสดงทุกแอปที่คุณมีสิทธิ์ใช้ [@help-f78a65b9] ถ้าไม่เจอแอปที่ต้องการ ให้หาตามลำดับนี้

1. กดแว่นขยายแล้วพิมพ์ชื่อแอป เช่น `Stock` เอกสารของรุ่น 2025 ระบุว่าพิมพ์ T-code ก็ค้นได้ [@help-03000c73]
2. เปิดเมนูผู้ใช้ (วงกลมตัวย่อชื่อคุณที่มุมขวาบน) เลือก App Finder แล้วไล่ดูตามกลุ่มแอป
3. ถ้ายังไม่เจอ แปลว่า role ของคุณไม่มีแอปนั้น ให้ส่งชื่อแอปกับ App ID จากภาคผนวก A ให้ทีมสิทธิ์

ช่องค้นหานี้หาเลขวัสดุหรือเลข PO ได้ด้วย แต่เฉพาะระบบที่ตั้ง Enterprise Search ไว้ ถ้าไม่ได้ตั้งจะหาได้แต่ชื่อแอป [@help-03000c73]

### ตั้งค่าส่วนตัว แทน SU3

เปิดเมนูผู้ใช้ เลือก Settings แล้วตั้งสองหน้านี้ก่อนเริ่มงาน

| หน้าใน Settings | ใช้ทำอะไร | เทียบกับ `SU3` |
|---|---|---|
| Default Values | ใส่ค่าที่ใช้ประจำ เช่น Plant, Purchasing Organization, Purchasing Group แล้วแอปเติมให้ในช่อง filter | แท็บ Parameters เช่น `WRK`, `EKO`, `EKG` [@help-5c1ac630] |
| Language and Region | รูปแบบวันที่ ทศนิยม และเวลา [@help-2922adb5] รุ่น 2020 หน้านี้แก้รูปแบบไม่ได้และไม่มีทศนิยม ให้ตั้งใน `SU3` [@ui5-ushell] | แท็บ Defaults |

ถ้าตั้ง Default Values แล้วแต่แอปไม่เติมค่าให้ ให้ดูชื่อ view มุมซ้ายบนของแอป (เลข 2 ใน [](#fig:fiori-list)) view ตรงนี้คือชุด filter ที่บันทึกไว้ เหมือน variant ใน SAP GUI เป็นคนละเรื่องกับ view ของวัสดุ ถ้าเลือก view อื่นนอกจาก Standard ระบบจะไม่ใช้ค่าตั้งต้นของคุณ ถ้าเป็น Standard อยู่แล้ว แอปนั้นอาจไม่รองรับค่าตั้งต้น หรือ role ของคุณยังไม่มี catalog (ชุดแอปที่ผูกไว้กับ role) ที่ต้องใช้ [@help-9b673480]

::: case คนหนึ่งเห็น 1.500 อีกคนเห็น 1,500
สองคนเปิดสต็อกเหล็กตัวเดียวกัน คนหนึ่งเห็น 1.500,000 KG อีกคนเห็น 1,500.000 KG คนแรกเข้าใจว่าเหลือหนึ่งกิโลครึ่ง ยอดในระบบเท่ากัน ต่างแค่รูปแบบทศนิยมของผู้ใช้ ให้เทียบหน้า Language and Region ของสองคน (รุ่น 2020 ดูใน `SU3`) ก่อนแจ้งว่าข้อมูลผิด
:::

### T-code ที่เปิดจาก launchpad

Tile ที่เป็น T-code เช่น Create Material เปิด SAP GUI ตัวเดิมในเบราว์เซอร์ ค่าตั้งต้นคือเปิดในแท็บใหม่ ส่วนแอป Fiori เปิดทับในแท็บเดิม [@help-b3e8dd57] ช่องข้อมูลเหมือนใน SAP GUI แต่ปุ่มย้ายที่

| หาอะไร | อยู่ตรงไหนในเบราว์เซอร์ |
|---|---|
| เมนูบาร์ (Material, Edit, Goto) | ปุ่ม More ในแถบหัวจอ [@help-ae2f6f1b] |
| ปุ่ม Save | ขวาล่างของจอ [@help-ae2f6f1b] |
| ช่องพิมพ์ T-code | ซ่อนอยู่ เปิดได้ที่ More > GUI Actions and Settings แล้วเลือก Show OK Code Field [@help-6039e457] |
| ช่องบังคับ | มีดอกจันที่ชื่อช่อง [@help-eba082f2] |

## หน้ารายการ และสถานะของแต่ละแถว

แอปวัสดุ แอป PO และแอป Monitor Material Coverage เปิดมาเป็นหน้ารายการ มี filter ด้านบนและตารางด้านล่าง ภาพนี้คือหน้าแรกของแอป Manage Product Master Data

```fiori
id: fiori-list
caption: หน้ารายการของ Manage Product Master Data กรองสี่ประเภทวัสดุแล้วกด Go
app: Manage Product Master Data
appN: 1
variant: {t: Standard, n: 2}
filters:
  - {l: Editing Status, v: All, sel: true, w: 9, n: 3}
  - {l: Product, v: "", vh: true, w: 14}
  - {l: Product Type, v: "ROH, HAWA, VERP, ERSA", vh: true, w: 27}
  - {l: Product Group, v: "", vh: true, w: 9}
filterActions: [{t: Go, e: true, n: 4}, {t: Adapt Filters (1), n: 5}]
body:
  - table:
      title: "Products (4)"
      actions: [Create, Copy, Copy with Preselection, Mass Processing, {icon: gear, n: 6}, {icon: sheet, n: 7}]
      sel: true
      nav: true
      cols: [{h: Product, w: 34}, {h: Product Type, w: 20}, {h: Product Group, w: 18}, {h: Base Unit of Measure, w: 20}]
      rows:
        - [{v: RM-STEEL-001, s: Draft, link: true, n: 8}, Raw materials (ROH), RM01, KG]
        - [{v: TG-LOCK-001, s: Locked by MMUSER02, link: true, n: 9}, Trading goods (HAWA), TG01, PC]
        - [{v: PK-CARTON-001, s: Unsaved Changes by MMUSER03, link: true, n: 10}, Packaging (VERP), PK01, PC]
        - [{v: SP-BEARING-001, link: true}, Spare parts (ERSA), SP01, PC]
notes:
  - "กดชื่อแอปเพื่อดูหน้าที่เพิ่งผ่านมา และกดกลับไปหน้านั้นได้ [@help-eb69e37c]"
  - "**View** คือชุด filter กับคอลัมน์ที่บันทึกไว้ เหมือน variant ใน SAP GUI ถ้ามีดอกจันต่อท้าย แปลว่าแก้แล้วยังไม่ได้เก็บ [@ui5-97fc0eaa]"
  - "**Editing Status** ใช้หาร่างที่ทำค้างไว้"
  - "เปลี่ยน filter แล้วตารางยังไม่เปลี่ยนจนกว่าจะกด Go [@ui5-4bd75905] กด Enter ในช่อง filter ก็ได้ผลเดียวกัน [@ui5-875e8af1]"
  - "เพิ่มหรือซ่อนช่อง filter ตัวเลขในวงเล็บคือจำนวน filter ที่มีค่าอยู่"
  - "เลือกคอลัมน์และการเรียงลำดับ"
  - "ส่งออกเป็นไฟล์ Excel"
  - "ร่างของคุณเองที่ยังไม่ได้ Save"
  - "มีคนกำลังแก้อยู่ตอนนี้"
  - "มีคนแก้ค้างไว้ และเวลาที่ระบบกันไว้ให้เขาหมดแล้ว"
```

ข้อความใต้เลขวัสดุบอกว่ามีร่างของวัสดุตัวนั้นค้างอยู่หรือไม่ และเป็นของใคร [@ui5-66050ea6]

| ข้อความ | แปลว่า | ทำอย่างไร |
|---|---|---|
| ไม่มีข้อความ | ไม่มีร่างค้างในแอป | เปิดแล้วกด Edit ได้ ถ้าติด lock อาจมีคนเปิดอยู่ใน `MM02` ซึ่งรายการนี้ไม่แสดง |
| Draft | งานที่คุณทำค้างไว้ | เปิดเข้าไป Save ให้เสร็จ หรือทิ้งด้วย Discard Draft |
| Locked by … | คนที่มีชื่อกำลังแก้ | รอ หรือโทรถาม |
| Unsaved Changes by … | คนนั้นทำค้างไว้จนหมดเวลา lock แล้ว | กด Edit ต่อได้ แต่งานที่เขาค้างไว้จะถูกลบ [@help-4030a8f5] ให้ถามเขาก่อน |

::: warn ตารางว่างไม่ได้แปลว่าไม่มีข้อมูล
อ่านข้อความกลางตารางก่อน ถ้าขึ้นต้นว่า `To start, set the relevant filters` แปลว่ายังไม่ได้ค้น ถ้ากด Go แล้วขึ้นต้นว่า `No data found` ให้ตรวจ filter ที่ซ่อนอยู่หลัง Adapt Filters ก่อน [@ui5-generic] ถ้า filter ถูกแล้วยังว่าง เหตุที่พบบ่อยที่สุดคือคุณไม่มีสิทธิ์ดูข้อมูลนั้น แอปจะไม่บอกเรื่องนี้ [@help-6a779d9b]
:::

## Draft, Apply และ Save

เรื่องนี้ต่างจาก SAP GUI มากที่สุด และทำให้คนที่เพิ่งย้ายมาเข้าใจผิดว่าบันทึกแล้ว ทันทีที่กด Create หรือ Edit ระบบสร้างร่างแยกไว้ต่างหาก สิ่งที่พิมพ์ลงไปอยู่ในร่าง ยังไม่เข้า `MARA` หรือ `MARC` จนกว่าจะกด Save ที่หน้าหลัก [@help-04838757] หน้าหลักคือหน้าที่เปิดเมื่อกดเลขวัสดุจากรายการ ส่วนหน้าย่อยคือหน้าที่เปิดเมื่อกดแถวข้างในต่อ เช่น หน้าของ plant 1000

```flow
caption: ข้อมูลที่พิมพ์ในแอปอยู่ในร่างก่อน และเข้าตารางจริงเมื่อกด Save ที่หน้าหลัก
nodes:
  - {id: a, at: [0, 0], t: "กด Create หรือ Edit", k: start}
  - {id: b, at: [1, 0], t: "ร่าง (draft)", s: "ระบบเก็บให้เองเป็นระยะ", k: doc}
  - {id: d, at: [2, 0], t: "กด Save", s: "ตรวจทุกช่องที่บังคับ", k: sap}
  - {id: e, at: [3, 0], t: "ตารางจริง", fields: ["MARA", "MARC", "MBEW"], k: table}
  - {id: s, at: [1, 1], t: "หน้าย่อย", s: "plant, storage location", k: proc}
  - {id: x, at: [2, 1], t: "Discard Draft", s: "ทิ้งร่าง ของเดิมยังอยู่", k: warn}
edges:
  - [a, b, สร้างร่าง]
  - [b, d]
  - [d, e, ผ่าน]
  - [s, b, Apply]
  - [b, x, เลิกทำ, {o: r, i: l}]
```

- แอปแบบนี้เก็บร่างให้เองราวทุก 20 วินาทีระหว่างที่พิมพ์ [@ui5-b0eb3cc0] ปิดเบราว์เซอร์แล้วกลับมาทำต่อได้ [@help-04838757]
- อย่าทิ้งร่างไว้นาน ถ้าหมดเวลา lock แล้วมีคนอื่นกด Edit ร่างของคุณจะหาย [@help-4030a8f5] และระบบลบร่างที่ไม่มีใครแตะเมื่อครบกำหนด ค่าตั้งต้นคือ 28 วัน แต่ละแอปตั้งต่างได้ [@help-896496ec]
- แถบล่างขึ้นว่า `Draft updated` แปลว่าร่างถูกเก็บแล้ว ไม่ได้แปลว่าบันทึกแล้ว รุ่น 2020 และ 2021 ใช้คำว่า `Draft saved` [@ui5-samm]
- กด Apply ในหน้าย่อย แปลว่าเก็บลงร่างแล้วถอยขึ้นหนึ่งชั้น ยังต้องกด Save ที่หน้าหลักอีกครั้ง [@ui5-b0eb3cc0]
- วัสดุใหม่ที่ยังไม่เคย Save มีแต่คนสร้างที่เห็น [@help-7c21d4be]
- ระหว่างที่คุณมีร่างค้าง คนอื่นแก้วัสดุตัวนั้นไม่ได้ จนกว่าจะหมดเวลา lock [@help-4030a8f5] ระยะเวลา lock ตั้งค่าได้ [@help-b45bc210] ให้ถามทีม IT ว่าระบบของคุณตั้งไว้กี่นาที

::: case คลังหาวัสดุใหม่ไม่เจอ
พนักงานสร้างวัสดุตอนเย็น กรอกครบ เห็นคำว่า Draft updated แล้วปิดจอกลับบ้าน เช้ามาคลังค้นไม่เจอเลย เพราะงานหยุดอยู่ที่ร่าง ก่อนเลิกงานทุกวันให้เปิดแอป ตั้ง Editing Status เป็น Own Draft แล้วกด Go ถ้ามีแถวขึ้นมา แปลว่ายังมีงานที่ไม่ได้ Save
:::

ปุ่มลัดที่ใช้บ่อย ใช้ได้กับแอปที่สร้างด้วยแม่แบบมาตรฐานของ SAP [@ui5-875e8af1] ตารางนี้ตรงกับรุ่น 2025 ปุ่ม Esc ไม่มีในรุ่น 2020 และ 2021 และอาจไม่มีในรุ่น 2022 ส่วน Ctrl+Shift+M ไม่พบในรุ่น 2023 และรุ่นก่อนหน้า [@ui5-generic]

| ปุ่ม | ทำอะไร |
|---|---|
| Ctrl+E | Edit |
| Ctrl+S | Save |
| Esc | Discard Draft ถ้าแก้ข้อมูลไปแล้ว ระบบจะถามก่อน กล่องที่ถามมีปุ่ม Discard ปุ่มเดียว ถ้ากด Esc พลาด ให้คลิกที่ว่างนอกกล่อง ร่างจะยังอยู่ |
| Enter ในช่อง filter | Go |
| Ctrl+Shift+M | เปิดรายการข้อความ error |
| F4 | เปิดรายการค่าให้เลือก เหมือนใน SAP GUI [@help-6b741a61] |

## สร้างวัสดุ เทียบกับ MM01

ตัวอย่างนี้สร้าง RM-STEEL-001 ตัวเดียวกับในบทที่ 5 ความหมายของแต่ละช่องเหมือนเดิม อ่านได้ในบทที่ 6 ถึง 11

1. เปิดแอป Manage Product Master Data ค้นก่อนว่ายังไม่มีวัสดุนี้ แล้วกด Create เหนือตาราง บางระบบกดแล้วมีรายการให้เลือกก่อน ให้เลือก Product [@help-e4030a6b]
2. หน้าต่าง Create Master Data Record เปิดขึ้น กรอกแล้วกด OK

```fiori
id: fiori-create
caption: หน้าต่างสร้างวัสดุ ใช้แทนจอ Initial Screen ของ MM01
dialog:
  title: Create Master Data Record
  body:
    - form:
        - {l: Product Number, v: RM-STEEL-001, w: 22, n: 1}
        - {l: Product Type, v: ROH, vh: true, req: true, w: 8, d: Raw materials, n: 2}
        - {l: Product Group, v: RM01, vh: true, w: 8, n: 3}
        - {l: Base Unit, v: KG, vh: true, req: true, w: 8, n: 4}
        - {l: Description, v: Steel sheet 1.2 mm, req: true, w: 26, n: 5}
        - {l: Reference Product, v: "", vh: true, w: 22, n: 6}
      cols: 2
  buttons: [{t: OK, e: true}, Cancel]
notes:
  - "คือ Material `MARA-MATNR` ปล่อยว่างถ้า Product Type ใช้เลขที่ระบบออกให้ [@help-e4030a6b]"
  - "คือ Material Type `MARA-MTART`"
  - "คือ Material Group `MARA-MATKL`"
  - "คือ Base Unit of Measure `MARA-MEINS` คิดให้จบก่อนกรอก เพราะเปลี่ยนทีหลังยาก (บทที่ 5)"
  - "คำอธิบายในภาษาที่ logon `MAKT-MAKTX`"
  - "ทำงานคล้าย Copy from ของ MM01 เมื่อเพิ่ม plant เดียวกับที่ต้นแบบมี ระบบจะคัดลอกข้อมูลของ plant นั้นมาให้ เลขต้นแบบไม่ถูกเก็บไว้ในวัสดุใหม่ [@help-9408f84f]"
```

3. หน้าของวัสดุเปิดขึ้นเป็นร่าง ไล่กรอกทีละแท็บ

```fiori
id: fiori-product
caption: หน้าหลักของวัสดุระหว่างสร้าง แท็บ General Information เก็บข้อมูลที่ใช้ร่วมกันทุก plant
app: Manage Product Master Data
header:
  title: Steel sheet 1.2 mm
  sub: RM-STEEL-001
  image: true
  status: {t: Draft, k: W}
  facts: [{l: Product Type, v: Raw materials (ROH)}, {l: Product Group, v: RM01, n: 1}]
  actions: [{t: Check, n: 2}, Edit Header]
tabs: [General Information, Classification, Purchasing, Distribution Chains, {t: Plants, n: 3}, {t: Valuation Areas, n: 4}]
active: 0
body:
  - section: Basic Data
    form:
      - {l: Division, v: "", vh: true, w: 8}
      - {l: Old Product Number, v: "", w: 16}
      - {l: Basic Product, v: "", w: 16, n: 5}
      - {l: Batch Management Required, cb: false}
      - {l: Is Marked for Deletion, cb: false}
  - section: Descriptions
    table:
      actions: [Create]
      cols: [{h: Language, w: 30}, {h: Product Description, w: 70}]
      rows: [[EN, {in: Steel sheet 1.2 mm, w: 30}]]
footer: {t: Draft updated, n: 6, buttons: [{t: Save, e: true, n: 7}, Discard Draft]}
notes:
  - "แก้ Product Group ของวัสดุเดิมด้วยปุ่ม Edit Header (สคริปต์รุ่น cloud 2408) [@help-57d77e35] ส่วนตาราง Product Groups ที่รุ่น 2025 มีในแท็บ General Information เป็นอีกที่หนึ่ง ต้องเลือก Product Group Type ด้วย [@help-e4030a6b]"
  - "ตรวจช่องที่ยังขาด แล้วค้นวัสดุที่อาจซ้ำ [@help-fea6944b]"
  - "ข้อมูลระดับ plant เช่น MRP กับ Purchasing Group อยู่ข้างในแท็บนี้"
  - "ข้อมูลของ Accounting 1 เช่น Valuation Class กับราคา"
  - "คือ Basic material `MARA-WRKST`"
  - "ร่างถูกเก็บแล้ว ยังไม่ได้บันทึก"
  - "ปุ่มเดียวที่ทำให้วัสดุมีตัวตนในระบบ"
```

4. กรอกข้อมูลของวัตถุดิบให้ครบตามตารางนี้ วัสดุใหม่ยังไม่มีแถว plant ให้เปิดแท็บ Plants กด Create แล้วหน้าของ plant จะเปิดขึ้น ใส่ 1000 ในช่อง Plant ที่แท็บ General Information กรอกช่องอื่นตามตาราง แล้วกด Apply แท็บ Valuation Areas ทำแบบเดียวกัน [@help-e4030a6b] เสร็จแล้วกด Check ที่หน้าหลัก
5. ถ้าไม่มีข้อความ error กด Save

| ข้อมูลของ RM-STEEL-001 | ที่อยู่ในแอป |
|---|---|
| น้ำหนักและ GTIN | General Information > Base Unit of Measure |
| 1 TO = 1,000 KG | General Information > Units of Measure |
| Order Unit `TO`, Purchasing Value Key | Purchasing |
| Purchase order text | Purchasing > Notes [@help-6915c453f] |
| Purchasing Group 101 | Plants > 1000 > Purchasing |
| MRP Type `PD`, MRP Controller 001, Availability Check `02` | Plants > 1000 > MRP Data |
| Lot-Sizing Procedure `EX`, Rounding Value 500 | Plants > 1000 > MRP Data > Lot-Size Data |
| Procurement Type `F`, Default Storage Location for External Procurement RM01, Planned Delivery Time 14, Goods Receipt Processing Time 1 | Plants > 1000 > MRP Data > Procurement |
| Scheduling Float Profile `000` (คือ SchedMargin key ใน `MM01`) | Plants > 1000 > MRP Data > Procurement |
| Storage Location RM01 กับ Storage Bin | Plants > 1000 > Storage Locations |
| Valuation Class 3000, Price Control V, ราคา 45.00 | Valuation Areas > 1000 |
| With Quantity Structure และ Material Origin ติ๊กทั้งคู่ ถ้าแอปไม่มี Material Origin ให้ติ๊กที่ Costing 1 ใน `MM02` | Valuation Areas > 1000 > Costing |

อ่านตามลำดับที่กด เช่น Plants > 1000 > MRP Data คือเปิดแท็บ Plants กดแถว 1000 แล้วเปิดแท็บ MRP Data ที่อยู่ของช่องในตารางนี้มาจากเอกสารของแอปรุ่น cloud 2608 [@help-46c3b853] ภาพของหน้า plant กับหน้า valuation area อยู่ในหัวข้อถัดไป

::: warn แอปใส่ Industry Sector เป็น M โดยไม่ถาม
ตอนสร้าง แอปกำหนด Industry Sector เป็น M ให้ทุกตัว [@help-04838757] และช่องนี้ดูได้จาก SAP GUI เท่านั้น [@help-e4030a6b] ค่านี้เปลี่ยนทีหลังไม่ได้ [@help-9a7cbd53] ถ้าบริษัทใช้ sector อื่น ให้สร้างด้วย `MM01`
:::

::: tip หาช่องที่ต้องกรอกไม่เจอ

- **Product Type ปิดไว้** ช่องและแท็บที่เห็นขึ้นกับ Product Type เหมือนรายการ view ใน `MM01` [@help-04838757]
- **ช่องถูกซ่อน** เช่น Consumption mode, Backflush และ Price unit ไม่อยู่บนหน้ามาตรฐาน key user เพิ่มให้ทุกคนได้ด้วย Adapt UI [@help-8e0c2282] เมนูนี้ต้องมี role SAP_UI_FLEX_KEY_USER และ SAP แนะนำให้แก้ในระบบทดสอบแล้วส่งขึ้น production ด้วย transport ไม่ให้แก้ใน production โดยตรง [@help-402b3925] ถ้าคุณเป็น key user แต่ไม่เห็นเมนูนี้ ให้ขอทีมสิทธิ์
- **แอปไม่มีช่องนั้น** สคริปต์ของ SAP รุ่น 2608 ระบุว่าแอปไม่ได้แสดงครบทุกฟิลด์ ให้ key user เพิ่มช่อง หรือสร้างด้วย tile Create Material ซึ่งคือ `MM01` แทน [@help-1f225271] ถ้าสร้างในแอปไปแล้ว ให้เติมช่องนั้นใน `MM02` ถ้า view ของช่องนั้นยังไม่ได้เปิด ให้เปิดด้วย `MM01` ก่อน
:::

ปุ่ม Check ตรวจของซ้ำให้เฉพาะตอนสร้าง ถ้าไม่ได้กด ระบบจะแจ้งตอน Save ครั้งแรก แต่กด Save อีกครั้งก็ผ่าน [@help-fea6944b] วิธีตั้งกฎว่าแบบไหนนับว่าซ้ำอยู่ในบทที่ 27

## เพิ่ม plant เทียบกับการ extend

ใน SAP GUI ต้องเปิด `MM01` ด้วยเลขเดิม เลือก view แล้วใส่ plant ใหม่ ในแอปให้เปิดวัสดุเดิม กด Edit แล้วเพิ่มแถวในตาราง Plants ตัวอย่างนี้เพิ่ม plant 1100 (คลังบางนา) ให้ RM-STEEL-001 เรื่องเดียวกับบทที่ 5

```fiori
id: fiori-plants
caption: แท็บ Plants ของวัสดุที่กด Edit แล้ว ใช้แถว 1000 เป็นต้นแบบของ 1100
app: Manage Product Master Data
header:
  title: Steel sheet 1.2 mm
  sub: RM-STEEL-001
  image: true
  status: {t: Draft, k: W}
  facts: [{l: Product Type, v: Raw materials (ROH)}, {l: Product Group, v: RM01}]
  actions: [Check, Edit Header]
tabs: [General Information, Classification, Purchasing, Distribution Chains, Plants, Valuation Areas]
active: 4
body:
  - table:
      title: "Plants (1)"
      actions: [{t: Create, n: 1}, {t: Copy, n: 2}, {icon: gear}]
      sel: true
      nav: true
      cols: [{h: Plant}]
      rows:
        - {c: [{v: Rayong Plant (1000), link: true, n: 3}], on: true}
footer: {t: Draft updated, buttons: [{t: Save, e: true}, Discard Draft]}
notes:
  - "เพิ่มแถวเปล่า แล้วกรอกทุกช่องเอง"
  - "คัดลอกข้อมูลระดับ plant ของแถวที่เลือก ยกเว้นเลข plant [@help-aa94e031]"
  - "ติ๊กช่องหน้าแถวต้นแบบก่อนกด Copy ถ้ากดที่ชื่อ plant หรือลูกศรท้ายแถว ระบบจะเปิดหน้าของ plant นั้นแทน"
```

1. ค้น RM-STEEL-001 เปิดเข้าไปแล้วกด Edit
2. ไปที่แท็บ Plants ติ๊กช่องหน้าแถว 1000 แล้วกด Copy
3. ข้อมูลที่ได้มายังไม่มีเลข plant ให้เปิดแท็บ General Information ของหน้า plant ใส่ 1100 ในช่อง Plant [@help-e4030a6b] แล้วแก้ค่าที่เป็นของระยองให้เป็นของบางนา [](#fig:fiori-plant) คือแท็บ MRP Data หลังแก้แล้ว รายการช่องที่ต้องทบทวนทั้งหมดอยู่ในตารางของบทที่ 5
4. กด Apply เพื่อกลับหน้าหลัก

```fiori
id: fiori-plant
caption: หน้าของ plant 1100 แท็บ MRP Data รวมช่องที่อยู่ใน MRP 1 ถึง MRP 4 ของ MM01
app: Manage Product Master Data
header:
  title: Bangna Distribution Center (1100)
  sub: RM-STEEL-001 Steel sheet 1.2 mm
  status: {t: Draft, k: W}
tabs: [General Information, International Trade, Sales, Purchasing, {t: MRP Data, n: 1}, Forecasting, {t: Storage Locations, n: 2}]
active: 4
body:
  - section: MRP Data
    form:
      - {l: MRP Type, v: PD, vh: true, w: 6}
      - {l: MRP Controller, v: "001", vh: true, w: 6, hot: true, n: 3}
      - {l: Availability Check, v: "02", vh: true, w: 6}
  - section: Lot-Size Data
    form:
      - {l: Lot-Sizing Procedure, v: EX, vh: true, w: 6}
      - {l: Rounding Value, v: "500", w: 10, d: KG}
      - {l: Safety Stock, v: "0", w: 10, d: KG}
  - section: Procurement
    cols: 2
    form:
      - {l: Procurement Type, v: F, vh: true, w: 6}
      - {l: Special Procurement Type, v: "", vh: true, w: 6, n: 4}
      - {l: Default Storage Location for External Procurement, v: FG01, vh: true, w: 8, hot: true, n: 5}
      - {l: Planned Delivery Time, v: "14", w: 6, n: 6}
      - {l: Goods Receipt Processing Time, v: "1", w: 6}
footer: {t: Draft updated, buttons: [{t: Apply, e: true, n: 7}]}
notes:
  - "กลุ่มย่อยในนี้มี MRP Data, Lot-Size Data, Procurement, Repetitive Manufacturing, MRP Areas, Planning และ Notes [@help-7c971ea4]"
  - "ตาราง storage location ของ plant นี้"
  - "ค่าที่คัดลอกมาคือ 001 ของระยอง รหัสนี้ตั้งแยกตาม plant (`T024D`) 001 ของบางนาจึงเป็นคนละคน (บทที่ 2) ให้ถามบางนาก่อนว่าใช้รหัสใด"
  - "ปล่อยว่างถ้าซื้อจากผู้ขาย ใส่รหัสโอนระหว่าง plant ถ้าให้ระยองส่งมาเติม (บทที่ 8)"
  - "ค่าที่คัดลอกมาคือ RM01 ซึ่งไม่มีใน plant 1100 ในภาพแก้เป็น FG01 แล้ว ช่อง Product Storage Location (`MARC-LGPRO`) ซึ่งไม่ได้วาดไว้ก็ต้องแก้ด้วย"
  - "นับเป็นวันปฏิทิน `MARC-PLIFZ`"
  - "เก็บลงร่างแล้วกลับหน้าหลัก ยังไม่ได้บันทึก [@help-e4030a6b]"
```

5. กดเปิดแถว 1100 อีกครั้ง ไปที่ Storage Locations ถ้ายังไม่มี FG01 ให้กด Create ใส่ Storage Location กับ Storage Bin หน้านี้ลึกสองชั้น จึงต้องกด Apply สองครั้งกว่าจะกลับถึงหน้าหลัก [@help-e4030a6b] ถ้ามีแถว RM01 ติดมาจากการคัดลอก ให้ลบออก เพราะ plant 1100 ไม่มีคลังนี้
6. ไปที่แท็บ Valuation Areas กด Create แล้วกรอกตามภาพถัดไป ราคาต้องให้บัญชียืนยันก่อน จากนั้นเปิดแท็บ Costing ติ๊ก With Quantity Structure กับ Material Origin ซึ่งเป็นช่องของ Costing 1 [@help-46c3b853] (ถ้าแอปไม่มี Material Origin ให้ติ๊กที่ Costing 1 ใน `MM02` หลังกด Save ในข้อ 7) แล้วกด Apply ข้ามข้อนี้ไม่ได้ เพราะเป็นข้อมูลเดียวกับ Accounting 1 ถ้าไม่มี การรับของเข้าคลังจะหยุดที่ `M7 090`
7. ที่หน้าหลัก กด Check แล้ว Save

```fiori
id: fiori-valuation
caption: หน้า Valuation Area ของ plant 1100 ใช้แทนแท็บ Accounting 1
app: Manage Product Master Data
header:
  title: New Record
  sub: Valuation Area
  status: {t: Draft, k: W}
tabs: [General Information, Valuation, Costing]
active: 0
body:
  - section: General Information
    form:
      - {l: Valuation Area, v: "1100", vh: true, req: true, w: 8, n: 1}
      - {l: Price Control Determination, v: "2", vh: true, w: 6, n: 2}
      - {l: Valuation Class, v: "3000", vh: true, w: 8, n: 3}
  - section: Valuation
    group: Current Period
    form:
      - {l: Price Control, v: V, vh: true, w: 6}
      - {l: Moving average price, v: "45.00", w: 14, d: THB, n: 4}
footer: {t: Draft updated, buttons: [{t: Apply, e: true}]}
notes:
  - "ปกติเท่ากับเลข plant `MBEW-BWKEY`"
  - "คือ Price Determination ใน Accounting 1 ค่า 2 คือ transaction-based `MBEW-MLAST`"
  - "บอกว่าลงบัญชีสต็อกตัวไหน `MBEW-BKLAS` (บทที่ 11)"
  - "ชื่อช่องราคาไม่เหมือนกันทุกรุ่น สคริปต์รุ่น cloud 2408 มีช่องเดียวชื่อ Inventory Price ใช้กับทั้งราคา V และ S [@help-57d77e35]"
```

ถ้าจะตรวจผล ให้เปิด `MM03` ใส่ plant 1100 แล้วไล่ดูว่าทุก view ที่ต้องใช้เปิดได้

## แก้วัสดุ เทียบกับ MM02

ค้นวัสดุ เปิดเข้าไป กด Edit แก้ แล้วกด Save [@help-d637b1db] ไม่ต้องเลือก view ก่อน เรื่องที่ต่างจาก `MM02` มีดังนี้

| เรื่อง | ในแอป |
|---|---|
| แก้คำอธิบาย น้ำหนัก สถานะ | General Information ส่วนสถานะทั้งบริษัทคือ Cross-Plant Product Status |
| แก้ค่าของ plant เช่น Planned Delivery Time | กดเปิดแถว plant แก้ กด Apply แล้วกด Save ที่หน้าหลัก |
| ข้อความ error | กดปุ่มข้อความในแถบล่าง แล้วกดที่ข้อความ ระบบพาไปช่องที่ผิด [@help-aac6f101] |
| ข้อความเตือน | ข้อความที่บริษัทตั้งเป็น warning ไว้ใน customizing จะไม่ขึ้นในแอป ต้องตั้งเป็น error จึงจะเห็น [@help-aac6f101] แต่แอปมีคำเตือนของตัวเองบางเรื่อง เช่น ตอนติ๊กเลิกใช้ [@help-7252b980] |
| แก้หลายตัวพร้อมกัน | เลือกตั้งแต่สองแถวในหน้ารายการ กด Mass Processing > Start [@help-4980048a] |
| ทำเครื่องหมายเลิกใช้ | Edit แล้วติ๊ก Is Marked for Deletion [@help-7252b980] ได้ที่ระดับ client, plant, distribution chain, storage location และ valuation type ถ้าติ๊กที่ plant ระบบติ๊กที่ storage location และ valuation type ของ plant นั้นให้ด้วย [@help-04838757] |
| ดูว่าใครแก้ | ใช้ `MM04` ได้เหมือนเดิม การแก้จากแอปอยู่ในประวัติชุดเดียวกัน ช่อง T-code จะขึ้น MM02 (F1602) [@help-4715c453] |

::: warn ข้อความเตือนที่เคยเห็นใน MM02 อาจไม่ขึ้นในแอป
ถ้าทีมเคยพึ่งข้อความเตือนใน `MM02` เช่น เตือนเมื่อช่องสำคัญว่าง ให้ทีม config เปิด `OMT4` (บทที่ 23) ดูก่อนย้ายมาใช้แอปว่าตั้งข้อความนั้นเป็น W หรือ E ข้อความที่เป็น W จะไม่ขึ้นในแอปเลย
:::

## ดูวัสดุ เทียบกับ MM03

แอปเปิดมาเป็นโหมดดูอยู่แล้ว ถ้าไม่กด Edit ก็แก้อะไรไม่ได้ ตารางนี้บอกว่า view ที่คุ้นเคยใน `MM03` ไปอยู่ตรงไหน แท็บ Sales กับ Storage ในตารางอยู่บนหน้าหลักของวัสดุ แต่ไม่ได้วาดไว้ใน [](#fig:fiori-product)

| View ใน SAP GUI | ที่อยู่ในแอป | ในแอปมีแค่ไหน |
|---|---|---|
| Basic data 1, 2 | General Information | ครบส่วนที่ใช้ประจำ ไม่มี Industry Sector |
| Classification | Classification | มี |
| Sales: sales org. 1, 2 | Distribution Chains > แถวของ sales org. กับช่องทางขาย | มี ระบบสร้างแถวภาษีให้ คุณใส่แค่ Tax Classification [@help-04838757] |
| Sales: General/Plant | Sales และ Plants > Sales | มี |
| Purchasing | Purchasing และ Plants > Purchasing | มี แยกสองที่ตามระดับข้อมูล |
| Foreign trade | Plants > International Trade | มีประเทศกำเนิดกับ Intrastat Group ไม่พบช่องพิกัดศุลกากร ให้ใส่ในแอป Classify Products - Commodity Codes (บทที่ 9) |
| MRP 1 ถึง 4 | Plants > MRP Data | บางช่องต้องให้ key user เพิ่ม เช่น Consumption mode [@help-8e0c2282] |
| Forecasting | Plants > Forecasting | เอกสารระบุเฉพาะข้อมูลทั่วไป เช่น Period Type และ Reset Forecast Model Automatically ไม่พบช่องเลือก Forecast model กับช่อง Alpha factor |
| Work scheduling | Plants > Work Scheduling | บางช่องต้องให้ key user เพิ่ม |
| Plant data / stor. 1, 2 | Storage, Plants > General Information, Plants > Storage Locations | มี |
| Warehouse management | ไม่มี | แท็บ Warehouse Management ในแอปเป็นข้อมูลของ EWM ไม่ใช่ WM แบบเดิม [@help-241613ec] |
| Quality management | Plants > Quality Management | มีตั้งแต่รุ่น 2022 [@help-04beff1e] |
| Accounting 1, 2 | Valuation Areas | มีราคาและ Valuation Class ไม่พบช่อง Total stock และ Total value |
| Costing 1 | Valuation Areas > Costing และ Plants > Costing | บางช่องต้องให้ key user เพิ่ม |
| Costing 2 | Valuation Areas > Other Prices | มี Planned Price 1 ถึง 3 พร้อมวันที่ และกลุ่ม Market Standard Cost Estimate |
| Plant stock, Stor. loc. stock | ไม่พบ | ใช้แอป Stock - Single Material |

คำว่า "ไม่พบ" แปลว่าหาไม่เจอในเอกสารของแอป ไม่ได้แปลว่าไม่มีแน่นอน ให้เปิดดูในระบบของคุณ ที่อยู่ของแต่ละแท็บมาจากเอกสารของรุ่น on-premise 2025 [@help-7c971ea4] และรายการฟิลด์ของรุ่น cloud 2608 [@help-46c3b853] ส่วน Plants > Work Scheduling กับ Plants > Costing ไม่อยู่ในรายการแท็บของ on-premise 2025 ถ้าเปิดแล้วไม่เห็น ให้ key user ดูใน Adapt UI [@help-8e0c2282]

ถ้าให้แผนกอื่นดูอย่างเดียว ใช้แอป Product (F2773) แทนได้ [@help-b34a125e] แอปนี้รวมข้อมูลของวัสดุหนึ่งตัวกับรายการผู้ขายและ PO ไว้หน้าเดียว เอกสารพูดถึงแต่การแสดงข้อมูล ไม่มีงานสร้างหรือแก้ [@help-3643f856]

## เปิด PO เทียบกับ ME21N

SAP แนะนำให้ใช้แอป Manage Purchase Orders แทน `ME21N` สำหรับสร้าง แก้ และดู PO [@help-28f49201] เปิด PO ตามลำดับนี้ ซึ่งมาจากสคริปต์ทดสอบของรุ่น cloud 2608 [@help-e4cf809e]

1. กด Create ในหน้ารายการ โดยไม่ต้องเลือกแถวไหนก่อน
2. กรอก Supplier (ผู้ขาย), Company Code, Purchasing Organization และ Purchasing Group ในแท็บ General Information
3. เพิ่มบรรทัดในตาราง Purchase Order Items ถ้ามี PR แล้ว เช่น PR 10000123 ของบทที่ 16 ให้กด Add from Document เลือกชนิดเอกสาร Purchase Requisition เลือกใบนั้น แล้วกด Add Items [@help-1ae71efd] ถ้าไม่มี PR ให้กด Create แล้วใส่ Material, Plant และ Order Quantity ถ้า Net Order Price ยังว่าง ให้ใส่ราคาด้วย
4. กดลูกศรท้ายบรรทัดเพื่อใส่วันส่งกับ storage location แล้วกด Apply กลับมา
5. กด Order

ถ้ากด Create ทั้งที่มี PR อยู่แล้ว PR ใบนั้นจะไม่ถูกปิด และ MRP จะนับของเข้าซ้ำ การอ้าง PR ในแอปนี้ทำได้ตั้งแต่รุ่น 2023 รุ่นก่อนหน้าให้ดูเลข 3 ในภาพ

ภาพนี้คือ PO 4500001234 ของบทที่ 16 ตอนที่ทำถึงข้อ 4

```fiori
id: fiori-po
caption: PO เหล็ก 0.500 ตันใน Manage Purchase Orders ก่อนกด Order
app: Manage Purchase Orders
header:
  title: Purchase Order
  sub: Siam Steel Supply (100001)
  status: {t: Draft, k: W}
tabs: [General Information, {t: Delivery and Invoice, n: 1}, Supplier Contact Data, Notes, Items]
active: 0
body:
  - section: General Information
    form:
      - {l: Purchasing Doc. Type, v: Standard PO (NB), sel: true, w: 18, n: 2}
      - {l: Supplier, v: "100001", vh: true, req: true, w: 10}
      - {l: Company Code, v: "1000", vh: true, req: true, w: 8}
      - {l: Purchasing Organization, v: "1000", vh: true, req: true, w: 8}
      - {l: Purchasing Group, v: "101", vh: true, req: true, w: 8}
      - {l: Currency, v: THB, vh: true, w: 8}
  - table:
      title: "Purchase Order Items (1)"
      actions: [Create, {t: Add from Document, n: 3}, Delete, {icon: gear}]
      sel: true
      nav: true
      cols: [{h: Item Category, w: 11}, {h: Material, w: 21}, {h: Short Text, w: 20}, {h: Plant, w: 11}, {h: Order Quantity, r: true, w: 13, n: 4}, {h: Net Order Price, r: true, w: 21, n: 5}]
      rows:
        - [Standard, {in: RM-STEEL-001, w: 17, vh: true}, Steel sheet 1.2 mm, {in: "1000", w: 7, vh: true}, {in: "0.500 TO", w: 10}, {in: "48,000.00 THB", w: 15}]
footer: {t: Draft updated, buttons: [{t: Order, e: true, n: 6}, Discard Draft]}
notes:
  - "Payment Terms อยู่แท็บนี้"
  - "ค่าตั้งต้นคือ NB เปลี่ยนไม่ได้หลังบันทึก [@help-ecc31656]"
  - "ดึงรายการจาก PR, info record หรือ contract ส่วน PR ใช้อ้างได้ตั้งแต่รุ่น 2023 [@help-1ae71efd] รุ่นก่อนหน้าให้สร้าง PO จากแอป Process Purchase Requisitions (รุ่น 2020 ชื่อ Manage Purchase Requisitions) [@help-59fd1db3]"
  - "หน่วย TO มาจาก info record เหมือนใน ME21N"
  - "ราคาต่อ 1 TO กดเปิดแถวเพื่อดู Price Unit, Tax Code, วันส่ง และ storage location"
  - "ปุ่มนี้คือ Save ของ PO [@help-e4cf809e] กดแล้วจึงได้เลข PO"
```

กด Order แล้วระบบตรวจทั้งใบ ถ้าไม่มีข้อความ error ระบบจึงสร้าง PO [@help-e4cf809e] วันส่งอยู่ในหน้าของรายการ ที่ Schedule Lines ส่วน GR-Bsd IV ของ ME21N อยู่ที่ Process Flow ชื่อเต็มว่า Goods-Receipt-Based Invoice Verification [@help-e4cf809e]

แอปทำแทน `ME21N` ได้ไม่หมด [@help-a6eabfe3] งานต่อไปนี้ให้กลับไปใช้ `ME21N` หรือแอป Create Purchase Order - Advanced ซึ่งก็คือ `ME21N` ในเบราว์เซอร์ [@help-28f49201]

- Stock transport order ระหว่าง plant
- เงื่อนไขราคาที่หัว PO (header conditions) และ down payment
- Document type ที่บริษัทสร้างเองโดยไม่ได้คัดลอกจาก NB มาทั้งชุด [@help-ecc31656] หรือที่ตั้ง field control (บังคับหรือซ่อนช่อง) ไว้เอง
- เงื่อนไขราคาที่บริษัทสร้างเอง แอปใช้ได้เฉพาะ pricing procedure มาตรฐาน [@help-ecc31656]

แอปไม่มี Hold, Park และ PO history [@help-a6eabfe3] แต่ใช้อย่างอื่นแทนได้ ถ้าจะพักใบไว้ก่อนให้ใช้ร่าง ถ้าจะดู PO history ให้เปิดหน้าของรายการ แล้วดู document flow (ผังเอกสารที่ต่อจาก PO)

PO ที่มีข้อมูลซึ่งแอปไม่รองรับ จะมีรูปตัว i ในหน้ารายการ กดแล้วเห็นว่าติดเรื่องอะไร ใบแบบนี้ทั้งดูและแก้ต้องทำใน Advanced ซึ่งกดไปเปิดจากหน้ารายการได้เลย [@help-ecc31656]

## รับของ เทียบกับ MIGO

แอป Post Goods Receipt for Purchasing Document ทำงานเดียว คือรับของตาม PO, stock transport order หรือ scheduling agreement [@help-9ddf8154] จอจึงสั้นกว่า `MIGO` มาก ใส่เลข PO ติ๊กแถวที่รับ ตรวจจำนวนกับ Storage Location แล้วกด Post ภาพนี้รับเหล็ก 500 KG ของวันที่ 15.12

```fiori
id: fiori-gr
caption: รับเหล็กตาม PO 4500001234 เลือกแถวแล้ว พร้อมกด Post
app: Post Goods Receipt for Purchasing Document
body:
  - form:
      - {l: Purchasing Document, v: "4500001234", vh: true, w: 14, n: 1}
  - section: General Information
    form:
      - {l: Document Date, v: 15.12.2026, date: true, req: true, w: 11}
      - {l: Posting Date, v: 15.12.2026, date: true, req: true, w: 11, n: 2}
      - {l: Delivery Note, v: DO-7781, w: 14, n: 3}
      - {l: Printing, v: No Print, sel: true, w: 14, n: 4}
  - section: Items
    table:
      actions: [{icon: gear, n: 5}]
      sel: true
      nav: true
      cols: [{h: Material, w: 19}, {h: Open Quantity, r: true, w: 10}, {h: Delivered, w: 15, n: 7}, {h: Plant, w: 8}, {h: Storage Location, w: 15, n: 8}, {h: Stock Type, w: 22, n: 9}, {h: Delivery Completed, w: 11}]
      rows:
        - {c: [{v: Steel sheet 1.2 mm, s: RM-STEEL-001, n: 6}, "0.500 TO", {in: "0.500 TO", w: 11}, Rayong Plant, {in: RM01, vh: true, w: 8}, {in: Unrestricted-Use, w: 16}, {cb: true, n: 10}], on: true}
footer: {buttons: [{t: Post, e: true, n: 11}]}
notes:
  - "ไม่รู้เลข PO ให้ค้นจากผู้ขาย [@help-31661de4]"
  - "กำหนดงวดบัญชีเหมือนใน MIGO `MKPF-BUDAT`"
  - "เลขใบส่งของ ระบบไม่บังคับ แต่ควรใส่ทุกครั้ง บัญชีใช้ค้นตอนลงบิล"
  - "ค่าตั้งต้นคือไม่พิมพ์ [@help-53b92207] ถ้าต้องการใบรับให้เปลี่ยนก่อน Post"
  - "เพิ่มคอลัมน์ เช่น Storage Bin กับ Distribution ส่วน Batch มีให้เลือกเมื่อ PO มีวัสดุที่คุม batch เฟืองนี้พบเฉพาะในเอกสารรุ่น cloud 2608 รุ่น on-premise อาจไม่มี [@help-582551c5]"
  - "ติ๊กช่องหน้าแถวที่รับจริง ใช้แทนการติ๊ก Item OK"
  - "จำนวนที่รับครั้งนี้"
  - "รายการให้เลือกคือ storage location ที่เปิดไว้ในวัสดุ ถ้าบริษัทตั้งให้ระบบเปิดเองตอนรับของ จะเห็นที่อื่นใน plant ด้วย [@help-31661de4]"
  - "รับเข้าช่องไหนของสต็อก มี Quality Inspection และ Blocked ให้เลือกด้วย"
  - "ติ๊กเมื่อผู้ขายส่งครบแล้ว"
  - "กดได้เมื่อเลือกอย่างน้อยหนึ่งแถว [@help-0b00d150]"
```

กด Post แล้วระบบแสดงเลข material document ในเรื่องของเราคือ 5000005678 ผลทางบัญชีเหมือน `MIGO` ทุกอย่าง คือสต็อกเพิ่ม 500 KG มูลค่าเพิ่ม 24,000 บาท

- **รับผิด** แอปนี้ยกเลิกใบรับไม่ได้ ให้ไปที่แอป Material Documents Overview แล้วยกเลิกจากที่นั่น [@help-31661de4]
- **ของแยกเก็บหลายที่** แบ่งจำนวนของรายการเดียวไปหลาย storage location หรือหลาย stock type ได้ [@help-31661de4] ใช้คอลัมน์ Distribution ถ้าไม่เห็นให้เปิดจากเฟือง (เลข 5 ในภาพ) [@help-582551c5]
- **หารายการไม่เจอ** รายการที่ติ๊ก Delivery Completed แล้ว หรือใช้ account assignment category ที่แอปไม่รองรับ จะไม่แสดง ในรุ่น 2020 วัสดุที่คุม serial number ก็ไม่แสดงด้วย ถ้าเป็นแบบนี้ทุกรายการ จะเลือก PO ใบนั้นไม่ได้เลย [@help-9ddf8154]
- **Movement type** แอปรองรับ 101, 103, 105, 161, 543 และ 545 [@help-de29287f] โดย 161 ใช้กับรายการที่ติ๊ก Returns Item ใน PO ส่วนงานอื่น เช่น คืนของด้วย 122 หรือ movement type ที่บริษัทสร้างเอง ใช้ Post Goods Movement ซึ่งคือ `MIGO` ในเบราว์เซอร์
- **ยังไม่แน่ใจว่าของครบหรือดี** ใน `MIGO` ใช้ 103 รับเข้า GR blocked stock ไว้ก่อนได้ แต่แอปนี้ใช้ 103 กับ 105 ไม่ได้ถ้ารายการติ๊ก GR-Bsd IV ไว้ เช่น PO ใบนี้ [@help-9ddf8154]

## ดูสต็อก เทียบกับ MMBE

แอป Stock - Single Material แสดงวัสดุหนึ่งตัวแยกตาม plant และ storage location เหมือน `MMBE` แต่เอกสารของรุ่น on-premise ไม่พูดถึงช่อง Reserved [@help-59bf7e54] ก่อนตอบใครว่ามีของเท่าไร ให้ดูยอดหลังหักของที่จองไว้ใน `MD04` หรือแอป Manage Material Coverage ([](#fig:fiori-manage)) ด้วย

```fiori
id: fiori-stock
caption: สต็อก RM-STEEL-001 หลังรับของวันที่ 15.12
app: Stock - Single Material
body:
  - form:
      - {l: Material, v: RM-STEEL-001, vh: true, w: 18}
      - {l: Unit of Measure, v: KG, vh: true, w: 6}
      - {l: Reporting Date, v: 15.12.2026, date: true, w: 11, n: 1}
  - table:
      actions: [{icon: gear, n: 2}]
      cols: [{h: Plant, w: 16}, {h: Storage Location, w: 18}, {h: Unrestricted-Use Stock, r: true, w: 16}, {h: Stock in Quality Inspection, r: true, w: 17}, {h: Blocked Stock, r: true, w: 12}, {h: Stock History, w: 21}]
      rows:
        - [Rayong Plant (1000), Raw materials (RM01), {v: "1,500 KG", n: 3}, "0 KG", "0 KG", {v: "(กราฟเล็ก)", link: true, n: 4}]
notes:
  - "ใส่วันที่ในอดีตเพื่อดูยอด ณ วันนั้นได้ ถ้าลบให้ว่าง จะเป็นยอดสิ้นงวดปัจจุบัน [@help-59bf7e54]"
  - "stock type บางตัวอาจซ่อนอยู่ เปิดคอลัมน์จากตรงนี้"
  - "ตรงกับ Unrestricted use ใน `MMBE`"
  - "ในจอจริงเป็นกราฟเล็ก กดแล้วเปิดกราฟใหญ่ในภาพถัดไป ตั้งแต่รุ่น 2023 คอลัมน์นี้ถูกซ่อนไว้ ให้กดเฟือง (เลข 2) แล้วติ๊ก Stock History ใน View Settings [@help-f22e2849] ทุกรุ่นต้องติ๊ก Show in Stock History ให้อย่างน้อยหนึ่งรายการด้วย จึงจะใช้กราฟได้ [@help-59bf7e54]"
```

```fiori
id: fiori-history
caption: กราฟ Stock History ของเหล็ก สิบเอ็ดจุดแรกคือยอดสิ้นงวด จุดสุดท้ายคือยอด ณ วันที่ในช่อง Reporting Date (ยอดก่อนเดือนธันวาคมเป็นตัวเลขสมมติ)
app: Stock - Single Material
body:
  - chart:
      title: RM-STEEL-001, Rayong Plant, RM01
      curve: true
      unit: KG
      h: 170
      n: 1
      points: [["01.26", 1400], ["02.26", 1100], ["03.26", 1600], ["04.26", 1200], ["05.26", 900], ["06.26", 1500], ["07.26", 1100], ["08.26", 1700], ["09.26", 1300], ["10.26", 900], ["11.26", 1000], ["15.12.26", 1500]]
notes:
  - "กราฟมีหนึ่งเส้นต่อหนึ่ง stock type เลือกจุดแล้วกด Zoom In เพื่อดูถึงรายวัน แอปนี้แสดงค่า Safety Stock เฉพาะในกราฟ ไม่แสดงในตาราง [@help-59bf7e54] เหล็กตัวนี้ตั้งไว้เป็น 0 จึงไม่ได้วาดในภาพ ค่าที่ตั้งไว้ในวัสดุยังดูได้ที่ MRP 2 (บทที่ 8)"
```

เลือกแถวของ plant แล้วไปแอปอื่นต่อได้ เช่น Manage Stock, Transfer Stock และ Material Documents Overview [@help-59bf7e54] การโอนใน plant เดียวกันจึงเริ่มจากหน้าสต็อกได้เลย ใน Transfer Stock - In-Plant คุณบอกแค่ว่าย้ายจากช่องไหนไปช่องไหน แอปเลือก movement type ให้เอง [@help-c9d9e257] ส่วน Manage Stock ใช้ตัดของเสียได้ [@help-31be7e54] และเบิกเข้า cost center ได้ตั้งแต่รุ่น 2023 [@help-50588f16] การเบิกเข้าใบสั่งผลิตยังต้องใช้ `MIGO` หรือ `CO27` (บทที่ 19)

ถ้าต้องดูหลายวัสดุพร้อมมูลค่าแบบ `MB52` ใช้ Stock - Multiple Materials ช่องมูลค่าจะเป็นศูนย์ถ้าไม่มีสิทธิ์ดูราคา [@help-177e7b57] เห็นเลขศูนย์แล้วอย่าเพิ่งสรุปว่าวัสดุไม่มีราคา

## ดู MRP เทียบกับ MD07 และ MD04

ผู้วางแผนใช้สองแอปต่อกัน Monitor Material Coverage - Net Segments บอกว่าวัสดุตัวไหนจะขาด ส่วน Manage Material Coverage เปิดรายละเอียดและสั่งงานได้ ครั้งแรกที่เปิด ระบบให้เลือกก่อนว่าคุณดูแล plant กับ MRP Controller ไหน เปลี่ยนทีหลังได้ในแอป My Area of Responsibility [@help-4ea74427] ระบบเทียบค่าที่เลือกกับช่อง MRP Controller ในวัสดุ (`MARC-DISPO`) ถ้าในวัสดุใส่รหัสของคนอื่น วัสดุจะไปขึ้นในรายการของคนนั้น ถ้าช่องว่างหรือเป็นรหัสที่ไม่มีใครเลือกไว้ วัสดุจะไม่ขึ้นในรายการของใครเลย

ตัวอย่างนี้ใช้สถานการณ์เดียวกับภาพ `MD04` ในบทที่ 14 คือเปิดดูวันที่ 18.12.2026 แล้วเห็นว่าเหล็กจะขาด 400 KG ในวันที่ 18.01.2027

```fiori
id: fiori-monitor
caption: วัสดุที่จะขาดภายใน 60 วัน แถบสีบอกว่าขาดเมื่อไร
app: Monitor Material Coverage - Net Segments
variant: {t: Standard}
filters:
  - {l: Shortage Definition, v: MRP Standard, sel: true, w: 14, n: 1}
  - {l: Shortage Evaluation Period, v: "60", sel: true, w: 8, d: days, n: 2}
  - {l: Material, v: "", vh: true, w: 14}
  - {l: Plant, v: "1000", vh: true, w: 8}
filterActions: [{t: Go, e: true}, Adapt Filters (3)]
body:
  - table:
      actions: [{t: Manage Materials, n: 3}, {icon: gear}]
      sel: true
      cols: [{h: Material, w: 27}, {h: Plant, w: 18}, {h: Stock Availability, w: 24}, {h: Safety Stock, r: true, w: 14}, {h: Master Data Issues, r: true, w: 17}]
      rows:
        - {c: [{v: Steel sheet 1.2 mm, s: RM-STEEL-001, link: true}, Rayong Plant, {bar: [{w: 52, k: S}, {w: 48, k: E}], n: 4}, "0 KG", {v: "0", n: 5}], on: true}
notes:
  - "กฎที่ใช้ตัดสินว่าขาด **MRP Standard** เทียบของที่จะเข้ากับของที่ต้องใช้ทั้งหมด [@help-5ab21556]"
  - "นับไปข้างหน้ากี่วัน รุ่น 2022 และรุ่นก่อนหน้าใช้ชื่อ Time till Shortage [@help-95e3f07e]"
  - "เลือกแถวแล้วกดปุ่มนี้ ระบบเปิดแอป Manage Material Coverage ของวัสดุตัวนั้น"
  - "เขียวคือพอ แดงคือต่ำกว่า safety stock [@help-42e1407e] ในภาพเริ่มแดงที่วันที่ 18.01"
  - "จำนวนปัญหาของข้อมูลหลักที่ MRP พบ มีตั้งแต่รุ่น 2022 ถ้าไม่เป็นศูนย์ ให้เปิดแอป Display MRP Master Data Issues จากคอลัมน์นี้ เพื่อดูว่าต้องแก้อะไร [@help-d7ae72ec]"
```

กฎ MRP Standard นับว่าขาดตั้งแต่ยอดต่ำกว่า safety stock ไม่ได้รอให้ติดลบ [@help-42e1407e] ถ้าตั้ง safety stock ไว้สูงเกินจริง รายการนี้จะยาวจนไม่มีใครดู ให้กลับไปทบทวนค่าในวัสดุ (บทที่ 8)

```fiori
id: fiori-manage
caption: รายละเอียดของเหล็ก ตัวเลขชุดเดียวกับ MD04 แต่มีปุ่มสั่งงานในตาราง
app: Manage Material Coverage
header:
  title: Steel sheet 1.2 mm
  sub: RM-STEEL-001
  actions: [{t: Start MRP Run, n: 1}]
tabs: [Stock / Requirements List, {t: Material Information, n: 2}, Notes]
active: 0
body:
  - table:
      actions: [{icon: gear}]
      cols: [{h: Date, w: 11}, {h: MRP Element, w: 25}, {h: Additional Information, w: 16}, {h: Actions, w: 24}, {h: Quantity, r: true, w: 11}, {h: Available, r: true, w: 13}]
      rows:
        - ["18.12.2026", Stock, "", "", "", "1,500"]
        - ["21.12.2026", {v: OrdRes 1000788, link: true}, Order reservation, "", "-1,200", "300"]
        - ["08.01.2027", {v: POitem 4500001260, link: true}, Purchase order, {b: Reschedule, n: 3}, "500", "800"]
        - ["11.01.2027", {v: DepReq SF-FRAME-001, link: true}, Dependent requirement, "", "-600", "200"]
        - ["18.01.2027", {v: DepReq SF-FRAME-001, link: true}, Dependent requirement, {b: Accept Shortage, n: 4}, "-600", {v: "-400", k: E, n: 5}]
notes:
  - "รัน MRP ของวัสดุตัวนี้จากหน้านี้เลย จะวางแผนชิ้นส่วนใน BOM ด้วยแบบ `MD02` หรือไม่ ขึ้นกับค่าที่ตั้งไว้ในเมนูผู้ใช้ [@help-c19127b0]"
  - "ข้อมูลของวัสดุและกราฟยอดคงเหลือ 42 วันข้างหน้า [@help-beea5a0c]"
  - "ปุ่มในแถวคือสิ่งที่ระบบแนะนำ ทางเลือกอื่นอยู่ในเมนูข้างปุ่ม [@help-9a8144de] แถวนี้แนะนำให้เลื่อน PO ออกไป ตรงกับ exception 15 ใน `MD04`"
  - "ปุ่มนี้ขึ้นที่ความต้องการแถวสุดท้ายของช่วงที่ขาด ระบบไม่ได้แนะนำให้กด ถ้ากดแปลว่ายอมรับว่าจะขาด บรรทัดนี้จะเลิกเป็นสีแดง แต่ของยังไม่มาเพิ่ม [@help-9a8144de]"
  - "ยอดติดลบคือวันที่ของขาด"
```

ในเรื่องนี้ ขั้นแรกให้กด Start MRP Run แล้ว MRP จะเสนอ PR 500 KG (ขาด 400 ปัดตาม Rounding Value) ถ้าบริษัทตั้งให้ส่ง PR ผ่านฝ่ายจัดซื้อก่อน ปุ่มที่แถว PR จะเป็น Hand Over ซึ่งทำได้เมื่อ PR มีแหล่งซื้อแล้ว ถ้าไม่ได้ตั้งไว้ ให้ใช้ Convert เปลี่ยน PR เป็น PO ถ้าปุ่มที่เห็นเป็น Edit ให้เปิดเมนูข้างปุ่มแล้วเลือก Convert [@help-9a8144de]

ภาพนี้คือแอปรุ่นใหม่ (F0251A) ซึ่งมาพร้อม S/4HANA 2023 [@help-c106b414] ในรุ่น on-premise ปุ่ม Manage Materials ยังพาไปแอปรุ่นเก่า (F0251) จนกว่าผู้ใช้แต่ละคนจะเปิดสวิตช์ในการตั้งค่าของแอป ซึ่งอยู่ในเมนูผู้ใช้มุมขวาบน [@help-95e3f07e] แอปรุ่นเก่าเสนอวิธีแก้ให้เลือก แต่ละวิธีมีดาวกำกับ สามดาวคือแก้ของขาดได้หมด [@help-09cd1556] กด Simulate เพื่อดูผลก่อนใช้จริงได้ [@help-0fc6b5b8]

ถ้าอยากได้จอเดิม แอป Monitor Stock / Requirements List คือ `MD04` ที่เปิดในเบราว์เซอร์ คำนวณใหม่ทุกครั้งที่เปิดเหมือนกัน [@help-daf35d93] จอนี้แสดง exception ครบทุกตัว ส่วนสองแอปข้างบนแสดงแค่บางตัว [@help-0fc6b5b8] เวลาไล่ปัญหา MRP จึงควรใช้ `MD04`

::: warn วัสดุไม่ขึ้นในแอป MRP
แอปแสดงเฉพาะวัสดุที่จะขาดตามกฎและช่วงวันที่เลือกไว้ [@help-5ab21556] ถ้าของพอ วัสดุไม่ขึ้นก็ถูกแล้ว ให้เปิด `MD04` ดูก่อน ถ้า `MD04` แสดงว่าขาดแต่แอปไม่ขึ้น ให้ตรวจสามอย่างใน plant นั้น

- มีข้อมูล MRP และ MRP Type ที่ใช้วางแผนได้ [@help-59a59557]
- MRP Controller ตรงกับที่ผู้วางแผนเลือกไว้ในแอป My Area of Responsibility
- MRP Type ไม่ได้ใช้ MRP procedure C (demand-driven replenishment) ซึ่งแอปนี้ไม่แสดง [@help-5ab21556]

ถ้าทั้งสามข้อไม่มีปัญหา ให้ดูใน `MD04` ว่ายอดที่ขาดอยู่ในส่วนของใบขาย (make-to-order บทที่ 20) หรือโครงการหรือไม่ แอปนี้ดูเฉพาะส่วนที่วางแผนรวมกัน [@help-5ab21556] ถ้าใช่ ให้เปิดแอป Monitor Material Coverage - Net and Individual Segments แทน ซึ่งแสดงส่วนของใบขายและโครงการด้วย [@help-1ab27d57]
:::

## งานที่ยังต้องเปิด SAP GUI

ถ้าทีมย้ายไป Fiori แล้ว งานเหล่านี้ยังต้องใช้ T-code ซึ่งเปิดจาก launchpad หรือจาก SAP GUI ก็ได้

| งาน | ใช้ | สิ่งที่พบในเอกสาร |
|---|---|---|
| ตั้งการสร้างหรือแก้วัสดุล่วงหน้าตามวันที่ | `MM11`, `MM12`, `MM13` | อธิบายไว้เฉพาะเมนูของ SAP GUI [@help-4115c453] |
| เปลี่ยน Material Type | `MMAM` | SAP ให้ใช้แอปชื่อ Change Material Type ซึ่งเป็นชื่อเดียวกับ `MMAM` [@help-3a1c6785] |
| เพิ่ม storage location ทีละหลายแห่ง | `MMSC` | แอปวัสดุเพิ่มได้ทีละแห่ง [@help-e4030a6b] ถ้าเพิ่มให้หลายวัสดุจากไฟล์ ใช้ Migration Cockpit ได้ (บทที่ 24) [@help-9c62e3f7] |
| ข้อมูล WM แบบเดิม | `MM01`, `MM02` | แอปมีแต่ข้อมูล EWM [@help-241613ec] |
| สร้างวัสดุที่ Industry Sector ไม่ใช่ M | `MM01` | แอปกำหนดเป็น M ให้เสมอ [@help-04838757] |
| โอนของข้าม plant ด้วย STO | `ME21N` หรือแอป Transfer Stock - Cross-Plant | แอป PO ไม่รองรับ [@help-a6eabfe3] แต่แอปโอนสร้าง STO ให้ได้ ถ้าตั้งค่า STO ไว้แล้ว และของนั้นไม่มี serial number และไม่ใช่ special stock [@help-6f35e156] |
| คืนของด้วย 122, เบิกเข้าใบสั่งผลิต, ใช้ movement type ที่บริษัทสร้างเอง | `MIGO` | แอปรับของลงรายการคืนได้แค่ 161 และ movement type ที่สร้างเองใช้ได้เฉพาะ MIGO [@help-de29287f] |
| ไล่ exception ให้ครบทุกตัว และเปิด Order Report | `MD04` | แอปแสดง exception แค่บางตัว และไม่มี Order Report ส่วน pegging ดูในแอปได้ [@help-0fc6b5b8] |
| ตั้ง Material Type, MRP Type, บัญชีอัตโนมัติ | `OMS2`, `OMDQ`, `OBYC` | เป็น customizing |

ช่อง "สิ่งที่พบในเอกสาร" เขียนตามที่ค้นเจอ ถ้าอยากรู้ว่ารุ่นของคุณมีแอปแทนหรือยัง ให้ค้นด้วย T-code ในเว็บ SAP Fiori apps reference library ซึ่งบอก App ID, role และ catalog (ชุดแอปที่ผูกไว้กับ role) ของแต่ละรุ่นด้วย [@help-0404eb6b]

## แอปหาย เปิดไม่ได้ หรือไม่มีข้อมูล

| อาการ | สาเหตุที่พบบ่อย | ทำอะไร หรือแจ้งใคร |
|---|---|---|
| ไม่มี tile และค้นชื่อแอปไม่เจอ | role ไม่มี catalog ของแอปนั้น [@help-21484a64] | ทีมสิทธิ์ ส่งชื่อแอปกับ App ID |
| หลัง logon ขึ้นว่า `Cannot find a space assigned to you` หรือ `Cannot find a page assigned to you` | role ยังไม่มี space หรือ page [@ui5-ushell] | ทีมสิทธิ์ |
| กด tile แล้วขึ้นว่า `Could not open app. Please try again later.` | บริการของแอปบนเซิร์ฟเวอร์ยังไม่เปิด [@help-c3e2632e] | Basis ส่งชื่อแอปกับเวลาที่กด |
| เปิดได้ แต่ไม่มีข้อมูล ไม่มีข้อความ error | ไม่มีสิทธิ์ดูข้อมูลของ plant หรือกลุ่มนั้น [@help-6a779d9b] | ทีมสิทธิ์ ส่งเลขวัสดุกับ plant |
| `SU53` ไม่ขึ้นอะไร ทั้งที่ข้อมูลไม่ครบ | แอปอ่านผ่าน CDS view ซึ่งกรองสิทธิ์โดยไม่ทิ้งร่องรอยใน `SU53` ต้องดูด้วย `SACM` [@help-6a779d9b] | ทีมสิทธิ์หรือ ABAP (บทที่ 25) |
| กลับมาจากแอปอื่นแล้วเห็นยอดเก่า | แอปบางตัวไม่อ่านข้อมูลใหม่ให้เมื่อย้อนกลับมา [@help-f1c2704c] | กด Go อีกครั้ง ถ้าแอปไม่มีปุ่ม Go เช่น Stock - Single Material ให้โหลดหน้าใหม่ในเบราว์เซอร์ |
| แก้วัสดุไม่ได้ ขึ้นว่ามีคน lock | มีร่างของคนอื่นค้างอยู่ หรือมีคนเปิดวัสดุนี้อยู่ใน `MM02` | คนที่มีชื่อในข้อความ |

เมื่อเปิดแอปค้างไว้ เมนูผู้ใช้จะมี App Support ข้างในรวมข้อมูลแบบเดียวกับ `SU53`, `/IWFND/ERROR_LOG` และ `ST22` ผู้ใช้กดดาวน์โหลดส่งให้ทีม IT ได้เอง [@help-2fb0c692] เมนูนี้ใช้ได้เมื่อผู้ดูแลระบบเปิดใช้และให้สิทธิ์คุณแล้ว

::: case คนเดียวเคยทำทั้งสายด้วย GUI พอย้ายแล้วแอปไม่ครบ
หัวหน้าคลังคนหนึ่งเคยเปิด PO ด่วน รับของ และเช็กสต็อกเองด้วย `ME21N`, `MIGO`, `MMBE` ในเอกสารของ SAP การเปิด PO เป็นงานของ Purchaser [@help-ecc31656] ส่วนการรับของกับดูสต็อกเป็นงานของ Warehouse Clerk หรือ Inventory Manager [@help-9ddf8154; @help-2ff3e63d] เขาได้ role ของคลังมา role เดียว จึงรับของและดูสต็อกได้ แต่ไม่มีแอปเปิด PO ก่อนวันย้ายให้ทีมสิทธิ์เทียบจาก T-code ที่แต่ละคนใช้จริง และถือโอกาสตัดสินใจว่าคนเดียวควรทำครบทั้งสายหรือไม่ (บทที่ 25)
:::

| งาน | Role มาตรฐานของ SAP |
|---|---|
| ข้อมูลหลักวัสดุ | SAP_BR_PRODMASTER_SPECIALIST [@help-04838757] |
| จัดซื้อ | SAP_BR_PURCHASER [@help-4d029b57] |
| รับของ โอนของ | SAP_BR_WAREHOUSE_CLERK [@help-0fb01827; @help-6f35e156] |
| ดูและปรับสต็อก | SAP_BR_INVENTORY_MANAGER [@help-31be7e54] ถ้าดูอย่างเดียว SAP_BR_WAREHOUSE_CLERK ก็พอ [@help-2ff3e63d] |
| วางแผนของซื้อ | SAP_BR_MATL_PLNR_EXT_PROC [@help-daf35d93] |

Role พวกนี้เป็นต้นแบบ บริษัทคัดลอกไปปรับเอง ชื่อจริงในระบบของคุณจึงมักขึ้นต้นด้วย Z

::: check ก่อนให้ทีมย้ายจาก GUI ไป Fiori
- ทุกคนเปิดแอปที่ต้องใช้ได้จริง ด้วย user ของตัวเอง ไม่ใช่ user ของทีมโครงการ
- Default Values และ Language and Region ตั้งครบ
- ทีมรู้ว่า Apply กับ Draft updated ยังไม่ใช่การบันทึก
- ทุกคนเช็ก Own Draft ของตัวเองก่อนเลิกงาน
- ข้อความเตือนของบริษัทที่ต้องมีจริง ตั้งเป็น error ใน `OMT4` แล้ว
- ช่องที่บริษัทใช้แต่ไม่อยู่บนหน้ามาตรฐาน ให้ key user เพิ่มแล้ว
- รู้ว่างานไหนยังต้องกลับไป SAP GUI และมีสิทธิ์ T-code นั้นอยู่
:::
