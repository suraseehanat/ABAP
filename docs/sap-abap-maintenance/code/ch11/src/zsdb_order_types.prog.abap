*----------------------------------------------------------------------*
* ชนิดข้อมูลของ ZSDB_ORDER_CREATE โปรแกรมไหนใช้ FORM ในนั้น ให้ใส่
* include นี้ไว้ก่อน ค่าทุกช่องเป็นรูปแบบภายใน ไม่ใช่รูปแบบบนจอ
*----------------------------------------------------------------------*
TYPES: BEGIN OF ty_order_line,
         bstkd TYPE bapisdhd1-purch_no_c,
         kunnr TYPE vbak-kunnr,
         vdatu TYPE vbak-vdatu,
         matnr TYPE vbap-matnr,
         menge TYPE vbap-kwmeng,
       END OF ty_order_line,
       ty_order_lines TYPE STANDARD TABLE OF ty_order_line WITH DEFAULT KEY.

TYPES: BEGIN OF ty_order_result,
         bstkd TYPE bapisdhd1-purch_no_c,
         vdatu TYPE vbak-vdatu,          " วันที่ขอในไฟล์
         type  TYPE bapiret2-type,       " S ผ่าน  E ไม่ผ่าน
         vbeln TYPE vbak-vbeln,
         saved TYPE vbak-vdatu,          " วันที่ที่อ่านกลับจาก VBAK
         text  TYPE string,
       END OF ty_order_result,
       ty_order_results TYPE STANDARD TABLE OF ty_order_result WITH DEFAULT KEY.
