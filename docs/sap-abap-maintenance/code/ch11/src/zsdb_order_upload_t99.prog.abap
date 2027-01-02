*----------------------------------------------------------------------*
* จอต้องอ่านค่าที่เราเขียนแล้วได้ค่าเดิม
* ผลขึ้นกับรูปแบบวันที่ของคนรัน test จึงต้องรันด้วย user สองรูปแบบ
*----------------------------------------------------------------------*
CLASS ltc_screen_values DEFINITION FOR TESTING RISK LEVEL HARMLESS DURATION SHORT.
  PRIVATE SECTION.
    METHODS day_below_13        FOR TESTING.
    METHODS day_above_12        FOR TESTING.
    METHODS quantity_has_no_dot FOR TESTING.
    METHODS read_back IMPORTING iv_date TYPE d RETURNING VALUE(rv_date) TYPE d.
ENDCLASS.

CLASS ltc_screen_values IMPLEMENTATION.
  METHOD day_below_13.
    cl_abap_unit_assert=>assert_equals( act = read_back( '20280302' ) exp = '20280302' ).
  ENDMETHOD.

  METHOD day_above_12.
    cl_abap_unit_assert=>assert_equals( act = read_back( '20280315' ) exp = '20280315' ).
  ENDMETHOD.

  METHOD quantity_has_no_dot.
    DATA lv_fval TYPE bdcdata-fval.
    gt_line-menge = '12.000'.
    PERFORM quantity_to_screen USING gt_line-menge CHANGING lv_fval.
    cl_abap_unit_assert=>assert_equals( act = lv_fval exp = '12' ).
  ENDMETHOD.

  METHOD read_back.
    DATA lv_fval TYPE bdcdata-fval.
    PERFORM date_to_screen USING iv_date CHANGING lv_fval.
    CALL FUNCTION 'CONVERT_DATE_TO_INTERNAL'
      EXPORTING
        date_external            = lv_fval
      IMPORTING
        date_internal            = rv_date
      EXCEPTIONS
        date_external_is_invalid = 1
        OTHERS                   = 2.
    IF sy-subrc <> 0.
      CLEAR rv_date.
    ENDIF.
  ENDMETHOD.
ENDCLASS.

*----------------------------------------------------------------------*
* ข้อความที่ VA01 ทิ้งไว้ต้องกลายเป็นเลขใบขายหรือเหตุที่ไม่ได้ใบ
*----------------------------------------------------------------------*
CLASS ltc_messages DEFINITION FOR TESTING RISK LEVEL HARMLESS DURATION SHORT.
  PRIVATE SECTION.
    DATA ms_result TYPE ty_order_result.
    METHODS saved_gives_the_number      FOR TESTING.
    METHODS error_text_is_kept          FOR TESTING.
    METHODS no_message_is_not_a_success FOR TESTING.
    METHODS read_one IMPORTING is_msg TYPE bdcmsgcoll.
ENDCLASS.

CLASS ltc_messages IMPLEMENTATION.
  METHOD saved_gives_the_number.
    read_one( VALUE #( msgtyp = 'S' msgid = 'V1' msgnr = '311'
                       msgv1 = 'Standard Order' msgv2 = '15101' ) ).
    cl_abap_unit_assert=>assert_equals( act = ms_result-vbeln exp = '0000015101' ).
    cl_abap_unit_assert=>assert_equals( act = ms_result-type exp = 'S' ).
  ENDMETHOD.

  METHOD error_text_is_kept.
    read_one( VALUE #( msgtyp = 'E' msgid = 'V1' msgnr = '382' msgv1 = 'FG-CABINET-004'
                       msgv2 = '1000' msgv3 = '10' msgv4 = 'EN' ) ).
    cl_abap_unit_assert=>assert_equals( act = ms_result-type exp = 'E' ).
    cl_abap_unit_assert=>assert_char_cp( act = ms_result-text exp = '*FG-CABINET-004*' ).
  ENDMETHOD.

  METHOD no_message_is_not_a_success.
    CLEAR gt_msg.
    PERFORM read_messages USING 0 CHANGING ms_result.
    cl_abap_unit_assert=>assert_equals( act = ms_result-type exp = 'E' ).
  ENDMETHOD.

  METHOD read_one.
    gt_msg = VALUE #( ( is_msg ) ).
    PERFORM read_messages USING 0 CHANGING ms_result.
  ENDMETHOD.
ENDCLASS.
