* ข้อมูลกลางของโปรแกรม
DATA: BEGIN OF gt_line OCCURS 0,
        bstkd LIKE bapisdhd1-purch_no_c,
        vdatu LIKE vbak-vdatu,
        matnr LIKE vbap-matnr,
        menge LIKE vbap-kwmeng,
        text(60) TYPE c,
      END OF gt_line.

DATA: BEGIN OF gt_po OCCURS 0,
        bstkd LIKE bapisdhd1-purch_no_c,
        vdatu LIKE vbak-vdatu,
      END OF gt_po.

DATA: gt_file   TYPE STANDARD TABLE OF string,
      gt_bdc    TYPE STANDARD TABLE OF bdcdata WITH HEADER LINE,
      gt_msg    TYPE STANDARD TABLE OF bdcmsgcoll,
      gt_result TYPE ty_order_results.
