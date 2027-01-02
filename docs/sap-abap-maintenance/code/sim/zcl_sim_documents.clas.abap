CLASS zcl_sim_documents DEFINITION PUBLIC CREATE PUBLIC.
* Simulation only: the documents of the sample company, see tools/CANON.md
  PUBLIC SECTION.
    CLASS-METHODS insert_all.
ENDCLASS.
CLASS zcl_sim_documents IMPLEMENTATION.
  METHOD insert_all.
    DATA: lt_open     TYPE STANDARD TABLE OF bsid,
          lt_cleared  TYPE STANDARD TABLE OF bsad,
          lt_customer TYPE STANDARD TABLE OF kna1,
          lt_log      TYPE STANDARD TABLE OF zfit_cm_log.

    lt_customer = VALUE #(
      ( mandt = sy-mandt kunnr = '0000200001' name1 = 'Bangkok Office Mart' )
      ( mandt = sy-mandt kunnr = '0000200011' name1 = 'Eastern Scrap Trading' )
      ( mandt = sy-mandt kunnr = '0000200015' name1 = 'Rayong Metal Recycling' ) ).

    lt_open = VALUE #( mandt = sy-mandt bukrs = '1000' buzei = '001' blart = 'DR' shkzg = 'S'
      ( kunnr = '0000200015' belnr = '1800000003' gjahr = '2027' budat = '20270114'
        xblnr = 'TC-7001-0006' dmbtr = '12840.00' )
      ( kunnr = '0000200011' belnr = '1800000058' gjahr = '2027' budat = '20271224'
        xblnr = 'TC-7012-0027' dmbtr = '10700.00' )
      ( kunnr = '0000200011' belnr = '1800000003' gjahr = '2028' budat = '20280106'
        xblnr = 'TC-7101-0004' dmbtr = '7704.00' )
      blart = 'DG' shkzg = 'H' rebzz = '001'
      ( kunnr = '0000200011' belnr = '1600000004' gjahr = '2028' budat = '20280111'
        xblnr = 'CN-7101-0001' dmbtr = '856.00' rebzg = '1800000058' rebzj = '2027' )
      ( kunnr = '0000200011' belnr = '1600000005' gjahr = '2028' budat = '20280112'
        xblnr = 'CN-7101-0002' dmbtr = '428.00' rebzg = '1800000003' rebzj = '2028' )
      ( kunnr = '0000200015' belnr = '1600000006' gjahr = '2028' budat = '20280113'
        xblnr = 'CN-7101-0003' dmbtr = '1712.00' rebzg = '1800000003' rebzj = '2027' ) ).

    lt_cleared = VALUE #( mandt = sy-mandt bukrs = '1000' buzei = '001'
      augbl = '1400000612' augdt = '20271228' kunnr = '0000200011'
      ( belnr = '1800000055' gjahr = '2027' budat = '20271210' blart = 'DR' shkzg = 'S'
        xblnr = 'TC-7012-0009' dmbtr = '8560.00' )
      ( belnr = '1600000038' gjahr = '2027' budat = '20271221' blart = 'DG' shkzg = 'H'
        xblnr = 'CN-7012-0003' dmbtr = '342.40'
        rebzg = '1800000055' rebzj = '2027' rebzz = '001' ) ).

    lt_log = VALUE #( mandt = sy-mandt bukrs = '1000' ernam = 'FIUSER01'
      ( belnr = '1600000005' gjahr = '2027' erdat = '20270129' erzet = '153000' )
      ( belnr = '1600000038' gjahr = '2027' erdat = '20271221' erzet = '101500' )
      ( belnr = '1600000004' gjahr = '2028' erdat = '20280111' erzet = '143000' )
      ( belnr = '1600000006' gjahr = '2028' erdat = '20280113' erzet = '094500' ) ).

    INSERT kna1 FROM TABLE lt_customer.
    INSERT bsid FROM TABLE lt_open.
    INSERT bsad FROM TABLE lt_cleared.
    INSERT zfit_cm_log FROM TABLE lt_log.
  ENDMETHOD.
ENDCLASS.
