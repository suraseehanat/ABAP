REPORT zppr_scrap_rate.
*----------------------------------------------------------------------*
* อัตราของเสียต่อใบสั่งผลิต = ของเสีย / ของดี x 100
* งานกลางคืน 02:00 หัวหน้ากะใช้ในประชุมเช้า
*----------------------------------------------------------------------*
TABLES: afko, afpo.

TYPES: BEGIN OF ty_order,
         aufnr TYPE afko-aufnr,
         gamng TYPE afko-gamng,
         igmng TYPE afko-igmng,
         matnr TYPE afpo-matnr,
       END OF ty_order.

TYPES: BEGIN OF ty_conf,
         rueck TYPE afru-rueck,
         rmzhl TYPE afru-rmzhl,
         aufnr TYPE afru-aufnr,
         xmnga TYPE afru-xmnga,
       END OF ty_conf.

TYPES ty_rate TYPE p LENGTH 5 DECIMALS 2.

TYPES: BEGIN OF ty_list,
         aufnr TYPE afko-aufnr,
         matnr TYPE afpo-matnr,
         gamng TYPE afko-gamng,
         igmng TYPE afko-igmng,
         scrap TYPE afru-xmnga,
         rate  TYPE c LENGTH 10,
       END OF ty_list.

DATA: gt_order TYPE STANDARD TABLE OF ty_order,
      gs_order TYPE ty_order,
      gt_conf  TYPE STANDARD TABLE OF ty_conf,
      gs_conf  TYPE ty_conf,
      gt_list  TYPE STANDARD TABLE OF ty_list,
      gs_list  TYPE ty_list,
      gv_scrap TYPE afru-xmnga,
      gv_rate  TYPE ty_rate,
      gv_known TYPE abap_bool,
      gv_over  TYPE i.

PARAMETERS     p_werks TYPE afpo-dwerk OBLIGATORY DEFAULT '1000'.
SELECT-OPTIONS s_gstrp FOR afko-gstrp OBLIGATORY.
SELECT-OPTIONS s_matnr FOR afpo-matnr.
PARAMETERS     p_limit TYPE ty_rate DEFAULT '3.00'.

START-OF-SELECTION.
  PERFORM read_orders.
  PERFORM build_list.
  PERFORM show_list.

*----------------------------------------------------------------------*
FORM read_orders.
  SELECT afko~aufnr afko~gamng afko~igmng afpo~matnr
    FROM afko INNER JOIN afpo ON afpo~aufnr = afko~aufnr
    INTO TABLE gt_order
    WHERE afpo~dwerk = p_werks
      AND afko~gstrp IN s_gstrp
      AND afpo~matnr IN s_matnr.
  IF gt_order IS INITIAL.
    RETURN.
  ENDIF.
  SORT gt_order BY aufnr.

* ไม่เอาครั้งที่ถูกยกเลิก และแถวที่เกิดจากการยกเลิก
  SELECT rueck rmzhl aufnr xmnga
    FROM afru INTO TABLE gt_conf
    FOR ALL ENTRIES IN gt_order
    WHERE aufnr = gt_order-aufnr
      AND stokz = space
      AND stzhl = '00000000'.
ENDFORM.

FORM build_list.
  LOOP AT gt_order INTO gs_order.
    CLEAR gv_scrap.
    LOOP AT gt_conf INTO gs_conf WHERE aufnr = gs_order-aufnr.
      gv_scrap = gv_scrap + gs_conf-xmnga.
    ENDLOOP.

    PERFORM calc_rate USING    gv_scrap gs_order-igmng
                      CHANGING gv_rate gv_known.
    IF gv_rate > p_limit.
      gv_over = gv_over + 1.
    ENDIF.

    CLEAR gs_list.
    gs_list-aufnr = gs_order-aufnr.
    gs_list-matnr = gs_order-matnr.
    gs_list-gamng = gs_order-gamng.
    gs_list-igmng = gs_order-igmng.
    gs_list-scrap = gv_scrap.
    IF gv_known = abap_true.
      gs_list-rate = |{ gv_rate }|.
    ELSE.
      gs_list-rate = 'No yield'.
    ENDIF.
    APPEND gs_list TO gt_list.
  ENDLOOP.
ENDFORM.

FORM calc_rate USING    pv_scrap TYPE afru-xmnga
                        pv_good  TYPE afko-igmng
               CHANGING pv_rate  TYPE ty_rate
                        pv_known TYPE abap_bool.
  CLEAR: pv_rate, pv_known.
* ยังไม่มีของดีสักตัว จึงยังไม่มีอัตรา ไม่ใช่ 0
  IF pv_good = 0.
    RETURN.
  ENDIF.
  pv_known = abap_true.
  pv_rate  = pv_scrap * 100 / pv_good.
ENDFORM.

FORM show_list.
  DATA: lo_table   TYPE REF TO cl_salv_table,
        lo_columns TYPE REF TO cl_salv_columns_table.

  MESSAGE |{ gv_over } of { lines( gt_list ) } orders above { p_limit } %| TYPE 'S'.
  TRY.
      cl_salv_table=>factory( IMPORTING r_salv_table = lo_table
                              CHANGING  t_table      = gt_list ).
      lo_columns = lo_table->get_columns( ).
      lo_columns->set_optimize( ).
      lo_columns->get_column( 'SCRAP' )->set_medium_text( 'Scrap' ).
      lo_columns->get_column( 'RATE' )->set_medium_text( 'Scrap %' ).
      lo_table->display( ).
    CATCH cx_salv_msg cx_salv_not_found.
      MESSAGE 'List cannot be displayed' TYPE 'E'.
  ENDTRY.
ENDFORM.

INCLUDE zppr_scrap_rate_t99.
