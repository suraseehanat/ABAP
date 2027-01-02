REPORT zsdi_order_file NO STANDARD PAGE HEADING LINE-SIZE 170.
*----------------------------------------------------------------------*
* งานกลางคืน สร้างใบขายจากไฟล์ของลูกค้าบน server         2019/05/14
* ไฟล์ = PO;วันขอรับ DD/MM/YYYY;วัสดุ;จำนวน;หมายเหตุ
* 2028/02/24 สร้างใบขายด้วย ZSDB_ORDER_CREATE แทนการคีย์ VA01
* 2028/03/01 รันซ้ำได้ จดทุก PO ใน ZSDT_FILE_LOG อ่านไฟล์ให้จบก่อนสร้าง
*            ใบที่ไม่ผ่านไม่หยุดใบอื่น ไฟล์ที่ครบแล้วย้ายไปโฟลเดอร์ done
*----------------------------------------------------------------------*
INCLUDE zsdb_order_types.
INCLUDE zsdi_order_file_top.

PARAMETERS: p_date  LIKE sy-datum OBLIGATORY,
            p_kunnr LIKE vbak-kunnr OBLIGATORY DEFAULT '0000200001',
            p_seen  AS CHECKBOX.       " คนดูใบที่ค้างแล้ว ให้จดว่าจบ

START-OF-SELECTION.
  PERFORM set_file_names.
  PERFORM lock_customer.
  PERFORM read_file.
  CHECK gt_file IS NOT INITIAL.        " ว่างได้ทางเดียว คือไฟล์นี้จบไปแล้ว
  PERFORM split_file.
  PERFORM read_known.
  PERFORM process_orders.
  PERFORM finish.

  INCLUDE zsdi_order_file_chk.
  INCLUDE zsdi_order_file_f01.
  INCLUDE zsdb_order_create.
  INCLUDE zsdi_order_file_t99.
