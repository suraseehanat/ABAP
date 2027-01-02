CLASS ltc_add_up DEFINITION FINAL FOR TESTING
  DURATION SHORT RISK LEVEL HARMLESS.

  PRIVATE SECTION.
    METHODS setup.
    METHODS part_of_it_delivered FOR TESTING.
    METHODS delivered_item_comes_first FOR TESTING.
    METHODS delivered_item_comes_second FOR TESTING.
    METHODS next_customer_starts_at_zero FOR TESTING.

    METHODS item
      IMPORTING iv_vbeln     TYPE vbap-vbeln
                iv_posnr     TYPE vbap-posnr
                iv_netwr     TYPE vbap-netwr
                iv_delivered TYPE lips-lfimg
                iv_lfsta     TYPE vbup-lfsta.
    METHODS total_of
      IMPORTING iv_kunnr         TYPE vbak-kunnr
      RETURNING VALUE(rv_opnval) TYPE vbak-netwr.
ENDCLASS.

CLASS ltc_add_up IMPLEMENTATION.
  METHOD setup.
    CLEAR: gt_total, gt_vbap, gt_vbup, gt_lips, gv_opnval.
    gt_kna1 = VALUE #( ( kunnr = 'A' ) ( kunnr = 'B' ) ).
    gt_vbak = VALUE #( ( vbeln = '1' kunnr = 'A' ) ( vbeln = '2' kunnr = 'B' ) ).
  ENDMETHOD.

  METHOD part_of_it_delivered.
    item( iv_vbeln = '1' iv_posnr = '000010' iv_netwr = 1000 iv_delivered = 4 iv_lfsta = 'B' ).
    cl_abap_unit_assert=>assert_equals( act = total_of( 'A' ) exp = 600 ).
  ENDMETHOD.

  METHOD delivered_item_comes_first.
    item( iv_vbeln = '1' iv_posnr = '000010' iv_netwr = 300 iv_delivered = 10 iv_lfsta = 'C' ).
    item( iv_vbeln = '1' iv_posnr = '000020' iv_netwr = 1000 iv_delivered = 0 iv_lfsta = 'A' ).
    cl_abap_unit_assert=>assert_equals( act = total_of( 'A' ) exp = 1000 ).
  ENDMETHOD.

  METHOD delivered_item_comes_second.
    item( iv_vbeln = '1' iv_posnr = '000010' iv_netwr = 1000 iv_delivered = 0 iv_lfsta = 'A' ).
    item( iv_vbeln = '1' iv_posnr = '000020' iv_netwr = 300 iv_delivered = 10 iv_lfsta = 'C' ).
    cl_abap_unit_assert=>assert_equals( act = total_of( 'A' ) exp = 1000 ).
  ENDMETHOD.

  METHOD next_customer_starts_at_zero.
    item( iv_vbeln = '1' iv_posnr = '000010' iv_netwr = 1000 iv_delivered = 0 iv_lfsta = 'A' ).
    item( iv_vbeln = '2' iv_posnr = '000010' iv_netwr = 300 iv_delivered = 10 iv_lfsta = 'C' ).
    cl_abap_unit_assert=>assert_equals( act = total_of( 'B' ) exp = 0 ).
  ENDMETHOD.

  METHOD item.
    APPEND VALUE #( vbeln = iv_vbeln posnr = iv_posnr kwmeng = 10 netwr = iv_netwr ) TO gt_vbap.
    APPEND VALUE #( vbeln = iv_vbeln posnr = iv_posnr lfsta = iv_lfsta ) TO gt_vbup.
    APPEND VALUE #( vgbel = iv_vbeln vgpos = iv_posnr lfimg = iv_delivered ) TO gt_lips.
  ENDMETHOD.

  METHOD total_of.
    PERFORM add_up.
    READ TABLE gt_total INTO DATA(ls_total) WITH KEY kunnr = iv_kunnr.
    rv_opnval = ls_total-opnval.
  ENDMETHOD.
ENDCLASS.
