REPORT zsdb_order_upload NO STANDARD PAGE HEADING LINE-SIZE 170.
*----------------------------------------------------------------------*
* คีย์ใบขายจากไฟล์ของลูกค้า                               2012/08/20
* ไฟล์ = PO;วันขอรับ DD/MM/YYYY;วัสดุ;จำนวน;หมายเหตุ บรรทัดแรกเป็นหัว
* 2015/02/11 ตัดตัวคั่นของวันที่ออก จะได้ใช้ได้ทุกเครื่อง
*----------------------------------------------------------------------*
INCLUDE zsdb_order_upload_top.
INCLUDE zsdb_order_upload_sel.

START-OF-SELECTION.
  PERFORM read_file.
  PERFORM split_lines.
  PERFORM key_orders.

  INCLUDE zsdb_order_upload_f01.
  INCLUDE zsdb_order_upload_t99.
