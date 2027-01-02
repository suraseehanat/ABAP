* หนึ่งแถวต่อหนึ่ง PO ในไฟล์ action บอกว่าจะทำอะไรกับ PO นี้
TYPES: BEGIN OF ty_po,
         bstkd  TYPE ty_order_line-bstkd,
         bstnk  TYPE vbak-bstnk,            " 20 ตัวแรก ไว้เทียบกับ VBAK
         hash   TYPE zsdt_file_log-hash,    " ลายนิ้วมือของวันที่ วัสดุ จำนวน
         error  TYPE string,                " บรรทัดแรกที่เสียของ PO นี้
         action TYPE c LENGTH 1,            " C สร้าง  S ข้าม  A ให้คนดู
         vbeln  TYPE vbak-vbeln,
         text   TYPE string,
       END OF ty_po.

TYPES: BEGIN OF ty_known,
         vbeln TYPE vbak-vbeln,
         bstnk TYPE vbak-bstnk,
       END OF ty_known.

DATA: gv_file TYPE string,
      gv_done TYPE string,
      gt_file TYPE STANDARD TABLE OF string,
      gt_line TYPE ty_order_lines,
      gt_po   TYPE STANDARD TABLE OF ty_po,
      gt_log  TYPE STANDARD TABLE OF zsdt_file_log,
      gt_vbak TYPE STANDARD TABLE OF ty_known,
      gv_new  TYPE i,
      gv_old  TYPE i,
      gv_open TYPE i.
