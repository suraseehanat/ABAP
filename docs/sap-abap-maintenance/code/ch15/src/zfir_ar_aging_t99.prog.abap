* รายการค้าง 14 ใบ ณ 31.01.2028 ชุดเดียวกับที่บัญชีลูกหนี้เทียบกับ FBL5N แล้ว
CLASS ltc_january DEFINITION FINAL FOR TESTING
  DURATION SHORT RISK LEVEL HARMLESS.

  PRIVATE SECTION.
    METHODS setup.
    METHODS all_customers_add_up FOR TESTING.
    METHODS each_customer_has_its_total FOR TESTING.
    METHODS buckets_of_all_customers FOR TESTING.
    METHODS buckets_add_up_to_the_total FOR TESTING.
    METHODS payment_is_with_its_invoice FOR TESTING.

    METHODS buckets_of
      IMPORTING iv_kunnr       TYPE bsid-kunnr OPTIONAL
      RETURNING VALUE(rv_text) TYPE string.
ENDCLASS.

CLASS ltc_january IMPLEMENTATION.
  METHOD setup.
    p_keyda = '20280131'.
    CLEAR gt_aging.
    gt_item = VALUE #( kunnr = '0000200001' bukrs = '1000' buzei = '001' shkzg = 'S' zbd1t = 30
      ( belnr = '0090041006' gjahr = '2027' budat = '20271220' zfbdt = '20271220' dmbtr = 56175 )
      ( belnr = '0090041009' gjahr = '2027' budat = '20271228' zfbdt = '20271228' dmbtr = 41730 )
      ( belnr = '0090041012' gjahr = '2028' budat = '20280105' zfbdt = '20280105' dmbtr = 32100 ) ).
    gt_item = VALUE #( BASE gt_item
                       kunnr = '0000200002' bukrs = '1000' buzei = '001' shkzg = 'S' zbd1t = 30
      ( belnr = '0090041004' gjahr = '2027' budat = '20271202' zfbdt = '20271202' dmbtr = 24075 )
      ( belnr = '0090041014' gjahr = '2028' budat = '20280107' zfbdt = '20280107' dmbtr = 34668 ) ).
    gt_item = VALUE #( BASE gt_item
                       kunnr = '0000200003' bukrs = '1000' buzei = '001' shkzg = 'S' zbd1t = 30
      ( belnr = '0090041001' gjahr = '2027' budat = '20271102' zfbdt = '20271102' dmbtr = 40125 )
      ( belnr = '0090041019' gjahr = '2028' budat = '20280119' zfbdt = '20280119' dmbtr = 16050 ) ).
    gt_item = VALUE #( BASE gt_item
                       kunnr = '0000200011' bukrs = '1000' buzei = '001' shkzg = 'S' zbd1t = 14
      ( belnr = '1800000058' gjahr = '2027' budat = '20271224' zfbdt = '20271224' dmbtr = 10700 )
      ( belnr = '1800000003' gjahr = '2028' budat = '20280106' zfbdt = '20280106' dmbtr = 7704 ) ).
    gt_item = VALUE #( BASE gt_item
                       kunnr = '0000200015' bukrs = '1000' buzei = '001' shkzg = 'S' zbd1t = 14
      ( belnr = '1800000003' gjahr = '2027' budat = '20270114' zfbdt = '20270114' dmbtr = 12840 ) ).
* เงินรับและใบลดหนี้ พร้อมใบแจ้งหนี้ที่อ้างถึง
    gt_item = VALUE #( BASE gt_item bukrs = '1000' shkzg = 'H' rebzz = '001'
      ( kunnr = '0000200003' belnr = '1400000003' gjahr = '2028' buzei = '002'
        rebzg = '0090041001' rebzj = '2027' budat = '20280120' zfbdt = '20271102' zbd1t = 30
        dmbtr = 20000 )
      ( kunnr = '0000200011' belnr = '1600000004' gjahr = '2028' buzei = '001'
        rebzg = '1800000058' rebzj = '2027' budat = '20280111' zfbdt = '20271224' zbd1t = 14
        dmbtr = 856 )
      ( kunnr = '0000200011' belnr = '1600000005' gjahr = '2028' buzei = '001'
        rebzg = '1800000003' rebzj = '2028' budat = '20280112' zfbdt = '20280106' zbd1t = 14
        dmbtr = 428 )
      ( kunnr = '0000200015' belnr = '1600000006' gjahr = '2028' buzei = '001'
        rebzg = '1800000003' rebzj = '2027' budat = '20280113' zfbdt = '20270114' zbd1t = 14
        dmbtr = 1712 ) ).
    PERFORM set_sign_and_days.
    PERFORM build_aging.
  ENDMETHOD.

  METHOD all_customers_add_up.
    DATA lv_total TYPE bsid-dmbtr.
    LOOP AT gt_aging INTO gs_aging.
      lv_total = lv_total + gs_aging-total.
    ENDLOOP.
    cl_abap_unit_assert=>assert_equals( act = lv_total exp = 253171 ).
  ENDMETHOD.

  METHOD each_customer_has_its_total.
    DATA lv_text TYPE string.
    LOOP AT gt_aging INTO gs_aging.
      lv_text = |{ lv_text }{ gs_aging-kunnr ALPHA = OUT } { gs_aging-total } |.
    ENDLOOP.
    cl_abap_unit_assert=>assert_equals( act = condense( lv_text )
      exp = `200001 130005.00 200002 58743.00 200003 36175.00 200011 17120.00 200015 11128.00` ).
  ENDMETHOD.

  METHOD buckets_of_all_customers.
    cl_abap_unit_assert=>assert_equals(
      act = buckets_of( )
      exp = `82818.00 / 139100.00 / 20125.00 / 0.00 / 11128.00` ).
  ENDMETHOD.

  METHOD buckets_add_up_to_the_total.
    DATA lv_sum TYPE bsid-dmbtr.
    LOOP AT gt_aging INTO gs_aging.
      lv_sum = gs_aging-ndue + gs_aging-d030 + gs_aging-d060
             + gs_aging-d090 + gs_aging-dmore.
      cl_abap_unit_assert=>assert_equals( act = lv_sum exp = gs_aging-total
                                          msg = |Customer { gs_aging-kunnr }| ).
    ENDLOOP.
  ENDMETHOD.

* 90041001 ยอด 40,125.00 หักเงินรับ 20,000.00 อยู่ในช่องเดียวกัน
  METHOD payment_is_with_its_invoice.
    cl_abap_unit_assert=>assert_equals(
      act = buckets_of( '0000200003' )
      exp = `16050.00 / 0.00 / 20125.00 / 0.00 / 0.00` ).
  ENDMETHOD.

  METHOD buckets_of.
    DATA ls_sum TYPE ty_aging.
    LOOP AT gt_aging INTO gs_aging.
      CHECK iv_kunnr IS INITIAL OR gs_aging-kunnr = iv_kunnr.
      ls_sum-ndue  = ls_sum-ndue  + gs_aging-ndue.
      ls_sum-d030  = ls_sum-d030  + gs_aging-d030.
      ls_sum-d060  = ls_sum-d060  + gs_aging-d060.
      ls_sum-d090  = ls_sum-d090  + gs_aging-d090.
      ls_sum-dmore = ls_sum-dmore + gs_aging-dmore.
    ENDLOOP.
    rv_text = |{ ls_sum-ndue } / { ls_sum-d030 } / { ls_sum-d060 } / |
           && |{ ls_sum-d090 } / { ls_sum-dmore }|.
  ENDMETHOD.
ENDCLASS.

* ทีละกติกา ใช้ใบสมมติใบเดียวหรือสองใบ
CLASS ltc_one_item DEFINITION FINAL FOR TESTING
  DURATION SHORT RISK LEVEL HARMLESS.

  PRIVATE SECTION.
    METHODS setup.
    METHODS credit_lowers_the_total FOR TESTING.
    METHODS due_on_key_date_is_not_late FOR TESTING.
    METHODS day_30_and_day_31 FOR TESTING.
    METHODS day_60_and_day_61 FOR TESTING.
    METHODS day_90_and_day_91 FOR TESTING.

    METHODS bucket_after
      IMPORTING iv_days          TYPE i
      RETURNING VALUE(rv_bucket) TYPE string.
ENDCLASS.

CLASS ltc_one_item IMPLEMENTATION.
  METHOD setup.
    p_keyda = '20280131'.
    CLEAR: gt_item, gt_aging.
  ENDMETHOD.

  METHOD credit_lowers_the_total.
    gt_item = VALUE #( kunnr = '0000200001' budat = p_keyda zfbdt = p_keyda
      ( shkzg = 'S' blart = 'RV' dmbtr = 100 )
      ( shkzg = 'H' blart = 'AB' dmbtr = 30 ) ).
    PERFORM set_sign_and_days.
    PERFORM build_aging.
    READ TABLE gt_aging INTO gs_aging INDEX 1.
    cl_abap_unit_assert=>assert_equals( act = gs_aging-total exp = 70 ).
  ENDMETHOD.

  METHOD due_on_key_date_is_not_late.
    cl_abap_unit_assert=>assert_equals( act = bucket_after( 0 ) exp = `NDUE` ).
    cl_abap_unit_assert=>assert_equals( act = bucket_after( 1 ) exp = `D030` ).
  ENDMETHOD.

  METHOD day_30_and_day_31.
    cl_abap_unit_assert=>assert_equals( act = bucket_after( 30 ) exp = `D030` ).
    cl_abap_unit_assert=>assert_equals( act = bucket_after( 31 ) exp = `D060` ).
  ENDMETHOD.

  METHOD day_60_and_day_61.
    cl_abap_unit_assert=>assert_equals( act = bucket_after( 60 ) exp = `D060` ).
    cl_abap_unit_assert=>assert_equals( act = bucket_after( 61 ) exp = `D090` ).
  ENDMETHOD.

  METHOD day_90_and_day_91.
    cl_abap_unit_assert=>assert_equals( act = bucket_after( 90 ) exp = `D090` ).
    cl_abap_unit_assert=>assert_equals( act = bucket_after( 91 ) exp = `DMORE` ).
  ENDMETHOD.

  METHOD bucket_after.
    CLEAR gt_aging.
    gt_item = VALUE #( ( shkzg = 'S' dmbtr = 100
                         budat = p_keyda - iv_days zfbdt = p_keyda - iv_days ) ).
    PERFORM set_sign_and_days.
    PERFORM build_aging.
    READ TABLE gt_aging INTO gs_aging INDEX 1.
    rv_bucket = COND #( WHEN gs_aging-ndue  <> 0 THEN `NDUE`
                        WHEN gs_aging-d030  <> 0 THEN `D030`
                        WHEN gs_aging-d060  <> 0 THEN `D060`
                        WHEN gs_aging-d090  <> 0 THEN `D090`
                        WHEN gs_aging-dmore <> 0 THEN `DMORE`
                        ELSE `no bucket` ).
  ENDMETHOD.
ENDCLASS.

* วันครบกำหนดของใบเดียว เรียก find_due_date ตรง ๆ
CLASS ltc_due_date DEFINITION FINAL FOR TESTING
  DURATION SHORT RISK LEVEL HARMLESS.

  PRIVATE SECTION.
    METHODS setup.
    METHODS net_days_only FOR TESTING.
    METHODS net_days_after_one_discount FOR TESTING.
    METHODS net_days_after_two_discounts FOR TESTING.
    METHODS credit_follows_its_invoice FOR TESTING.
    METHODS same_number_of_another_year FOR TESTING.
    METHODS credit_without_an_invoice FOR TESTING.
    METHODS credit_with_its_own_terms FOR TESTING.
    METHODS invoice_is_not_in_the_list FOR TESTING.

    METHODS due_date_of
      IMPORTING is_item       TYPE ty_item
      RETURNING VALUE(rv_due) TYPE bsid-zfbdt.
ENDCLASS.

CLASS ltc_due_date IMPLEMENTATION.
  METHOD setup.
* ใบแจ้งหนี้เลขเดียวกันสองปี ครบกำหนด 28.01.2027 กับ 20.01.2028
    gt_item = VALUE #( bukrs = '1000' belnr = '1800000003' buzei = '001' shkzg = 'S' zbd1t = 14
      ( gjahr = '2028' zfbdt = '20280106' )
      ( gjahr = '2027' zfbdt = '20270114' ) ).
  ENDMETHOD.

  METHOD net_days_only.
    cl_abap_unit_assert=>assert_equals( exp = '20280131'
      act = due_date_of( VALUE #( shkzg = 'S' budat = '20280103' zfbdt = '20280101'
                                  zbd1t = 30 ) ) ).
  ENDMETHOD.

  METHOD net_days_after_one_discount.
    cl_abap_unit_assert=>assert_equals( exp = '20280131'
      act = due_date_of( VALUE #( shkzg = 'S' budat = '20280103' zfbdt = '20280101'
                                  zbd1t = 10 zbd2t = 30 ) ) ).
  ENDMETHOD.

  METHOD net_days_after_two_discounts.
    cl_abap_unit_assert=>assert_equals( exp = '20280131'
      act = due_date_of( VALUE #( shkzg = 'S' budat = '20280103' zfbdt = '20280101'
                                  zbd1t = 10 zbd2t = 20 zbd3t = 30 ) ) ).
  ENDMETHOD.

  METHOD credit_follows_its_invoice.
    cl_abap_unit_assert=>assert_equals( exp = '20280120'
      act = due_date_of( VALUE #( shkzg = 'H' budat = '20280112' zfbdt = '20280112' bukrs = '1000'
                                  rebzg = '1800000003' rebzj = '2028' rebzz = '001' ) ) ).
  ENDMETHOD.

  METHOD same_number_of_another_year.
    cl_abap_unit_assert=>assert_equals( exp = '20270128'
      act = due_date_of( VALUE #( shkzg = 'H' budat = '20280113' zfbdt = '20280113' bukrs = '1000'
                                  rebzg = '1800000003' rebzj = '2027' rebzz = '001' ) ) ).
  ENDMETHOD.

  METHOD credit_without_an_invoice.
    cl_abap_unit_assert=>assert_equals( exp = '20280112'
      act = due_date_of( VALUE #( shkzg = 'H' budat = '20280114' zfbdt = '20280112'
                                  zbd1t = 14 ) ) ).
  ENDMETHOD.

* V ในช่อง Invoice ref. คือใบลดหนี้ที่มีวันครบกำหนดของตัวเอง
  METHOD credit_with_its_own_terms.
    cl_abap_unit_assert=>assert_equals( exp = '20280126'
      act = due_date_of( VALUE #( shkzg = 'H' budat = '20280114' zfbdt = '20280112'
                                  zbd1t = 14 rebzg = 'V' ) ) ).
  ENDMETHOD.

  METHOD invoice_is_not_in_the_list.
    cl_abap_unit_assert=>assert_equals( exp = '20280126'
      act = due_date_of( VALUE #( shkzg = 'H' budat = '20280114' zfbdt = '20280112' bukrs = '1000'
                                  zbd1t = 14 rebzg = '1800000099' rebzj = '2027' ) ) ).
  ENDMETHOD.

  METHOD due_date_of.
    PERFORM find_due_date USING is_item CHANGING rv_due.
  ENDMETHOD.
ENDCLASS.

* คำตอบของ AUTHORITY-CHECK สมมติเอง ตรวจว่าโปรแกรมตัดสินใจถูก
CLASS ltc_rights DEFINITION FINAL FOR TESTING
  DURATION SHORT RISK LEVEL HARMLESS.

  PRIVATE SECTION.
    METHODS setup.
    METHODS both_rights_given FOR TESTING.
    METHODS other_company_code_only FOR TESTING.
    METHODS no_such_right_at_all FOR TESTING.
    METHODS no_right_for_customers FOR TESTING.
    METHODS not_checked_is_a_no FOR TESTING.

    METHODS answer
      IMPORTING iv_object TYPE csequence
                iv_value  TYPE csequence
                iv_subrc  TYPE sy-subrc.
    METHODS missing
      RETURNING VALUE(rv_text) TYPE string.
ENDCLASS.

CLASS ltc_rights IMPLEMENTATION.
  METHOD setup.
    CLEAR gt_right.
  ENDMETHOD.

  METHOD both_rights_given.
    answer( iv_object = 'F_BKPF_BUK' iv_value = '1000' iv_subrc = 0 ).
    answer( iv_object = 'F_BKPF_KOA' iv_value = 'D'    iv_subrc = 0 ).
    cl_abap_unit_assert=>assert_equals( act = missing( ) exp = `` ).
  ENDMETHOD.

* มีสิทธิ์ก้อนนี้ แต่ของ company code อื่น
  METHOD other_company_code_only.
    answer( iv_object = 'F_BKPF_BUK' iv_value = '1000' iv_subrc = 4 ).
    answer( iv_object = 'F_BKPF_KOA' iv_value = 'D'    iv_subrc = 0 ).
    cl_abap_unit_assert=>assert_equals( act = missing( )
      exp = `You are not authorized to display receivables: F_BKPF_BUK 1000` ).
  ENDMETHOD.

* ไม่มีสิทธิ์ก้อนนี้เลย เช่น คนของฝ่ายขาย
  METHOD no_such_right_at_all.
    answer( iv_object = 'F_BKPF_BUK' iv_value = '1000' iv_subrc = 12 ).
    answer( iv_object = 'F_BKPF_KOA' iv_value = 'D'    iv_subrc = 12 ).
    cl_abap_unit_assert=>assert_equals( act = missing( )
      exp = `You are not authorized to display receivables: F_BKPF_BUK 1000 F_BKPF_KOA D` ).
  ENDMETHOD.

  METHOD no_right_for_customers.
    answer( iv_object = 'F_BKPF_BUK' iv_value = '1000' iv_subrc = 0 ).
    answer( iv_object = 'F_BKPF_KOA' iv_value = 'D'    iv_subrc = 4 ).
    cl_abap_unit_assert=>assert_equals( act = missing( )
      exp = `You are not authorized to display receivables: F_BKPF_KOA D` ).
  ENDMETHOD.

* ถ้ามีคนเอา PERFORM read_rights ออก ต้องไม่กลายเป็นผ่านทุกคน
  METHOD not_checked_is_a_no.
    cl_abap_unit_assert=>assert_equals( act = missing( )
      exp = `Authorizations were not checked` ).
  ENDMETHOD.

  METHOD answer.
    APPEND VALUE #( object = iv_object value = iv_value subrc = iv_subrc ) TO gt_right.
  ENDMETHOD.

  METHOD missing.
    PERFORM find_missing_right CHANGING rv_text.
  ENDMETHOD.
ENDCLASS.
