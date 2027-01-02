REPORT zsdb_order_upload NO STANDARD PAGE HEADING LINE-SIZE 170.
*----------------------------------------------------------------------*
* คีย์ใบขายจากไฟล์ของลูกค้า                               2012/08/20
* ไฟล์ = PO;วันขอรับ DD/MM/YYYY;วัสดุ;จำนวน;หมายเหตุ บรรทัดแรกเป็นหัว
* 2015/02/11 ตัดตัวคั่นของวันที่ออก จะได้ใช้ได้ทุกเครื่อง
* 2028/02/21 เขียนค่าตามรูปแบบของคนรัน เก็บข้อความ อ่านใบที่ได้กลับมาเทียบ
*            เพิ่มทางเข้าด้วย BAPI และโหมดเทียบไฟล์กับใบขายที่มีอยู่
*----------------------------------------------------------------------*
INCLUDE zsdb_order_types.
INCLUDE zsdb_order_upload_top.
INCLUDE zsdb_order_upload_sel.

START-OF-SELECTION.
  PERFORM read_file.
  PERFORM split_lines.
  CASE 'X'.
    WHEN p_bdc.  PERFORM key_orders.
    WHEN p_bapi. PERFORM call_bapi.
    WHEN p_comp. PERFORM compare_orders.
  ENDCASE.
  PERFORM show_result.

  INCLUDE zsdb_order_upload_f01.
  INCLUDE zsdb_order_create.
  INCLUDE zsdb_order_upload_t99.
