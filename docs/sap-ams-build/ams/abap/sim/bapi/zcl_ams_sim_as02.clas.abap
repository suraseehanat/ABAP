"! Simulation only: changes an asset the way AS02 and BAPI_FIXEDASSET_CHANGE do, with the refusals the book talks about.
"! We assume that SAP hands the writing to its update task (see zcl_ams_change_sap). Here it happens at once, but inside one
"! transaction of the database, together with the update function of ZAMS_MESSAGE. COMMIT WORK keeps both, ROLLBACK WORK
"! takes both back.
CLASS zcl_ams_sim_as02 DEFINITION PUBLIC FINAL CREATE PUBLIC.
  PUBLIC SECTION.
    METHODS constructor
      IMPORTING iv_company_code TYPE anla-bukrs
                iv_asset_no     TYPE anla-anln1
                iv_sub_no       TYPE anla-anln2.
    METHODS change
      IMPORTING is_general       TYPE bapi1022_feglg001
                is_generalx      TYPE bapi1022_feglg001x
                is_inventory     TYPE bapi1022_feglg011
                is_inventoryx    TYPE bapi1022_feglg011x
                is_time          TYPE bapi1022_feglg003
                is_timex         TYPE bapi1022_feglg003x
      RETURNING VALUE(rs_return) TYPE bapiret2.
  PRIVATE SECTION.
    TYPES:
      BEGIN OF ty_name,
        bapi TYPE string,
        sap  TYPE string,
      END OF ty_name,
      ty_names TYPE STANDARD TABLE OF ty_name WITH DEFAULT KEY.
    DATA mv_company_code TYPE anla-bukrs.
    DATA mv_asset_no TYPE anla-anln1.
    DATA mv_sub_no TYPE anla-anln2.
    DATA mv_asset_class TYPE anla-anlkl.

    METHODS change_record
      IMPORTING is_general    TYPE bapi1022_feglg001
                is_generalx   TYPE bapi1022_feglg001x
                is_inventory  TYPE bapi1022_feglg011
                is_inventoryx TYPE bapi1022_feglg011x
      RAISING   zcx_ams_change.
    METHODS change_interval
      IMPORTING is_time  TYPE bapi1022_feglg003
                is_timex TYPE bapi1022_feglg003x
      RAISING   zcx_ams_change.
    METHODS check_lock RAISING zcx_ams_change.
    METHODS check_year IMPORTING iv_from TYPE d RAISING zcx_ams_change.
    "! Copies the marked fields. A field that the screen layout has closed ends it.
    METHODS take
      IMPORTING is_values TYPE any
                is_marks  TYPE any
                it_names  TYPE ty_names
      CHANGING  cs_row    TYPE any
      RAISING   zcx_ams_change.
    "! The message SAP has raised last, in the structure of a BAPI
    METHODS last_message RETURNING VALUE(rs_return) TYPE bapiret2.
ENDCLASS.

CLASS zcl_ams_sim_as02 IMPLEMENTATION.
  METHOD constructor.
    mv_company_code = iv_company_code.
    mv_asset_no = iv_asset_no.
    mv_sub_no = iv_sub_no.
  ENDMETHOD.

  METHOD change.
    DATA lv_text TYPE string.
    TRY.
        check_lock( ).
        change_record( is_general = is_general is_generalx = is_generalx
                       is_inventory = is_inventory is_inventoryx = is_inventoryx ).
        IF is_timex-from_date = abap_true.
          change_interval( is_time = is_time is_timex = is_timex ).
        ENDIF.
        MESSAGE s008(bapi1022) WITH |{ mv_asset_no ALPHA = OUT }| |{ mv_sub_no ALPHA = OUT }| INTO lv_text.
      CATCH zcx_ams_change INTO DATA(lx_change).
        MESSAGE ID lx_change->if_t100_message~t100key-msgid TYPE 'E' NUMBER lx_change->if_t100_message~t100key-msgno
          WITH lx_change->if_t100_dyn_msg~msgv1 lx_change->if_t100_dyn_msg~msgv2
               lx_change->if_t100_dyn_msg~msgv3 lx_change->if_t100_dyn_msg~msgv4 INTO lv_text.
    ENDTRY.
    rs_return = last_message( ).
  ENDMETHOD.

  METHOD check_lock.
    SELECT SINGLE guname
      FROM zams_sim_lock
      WHERE bukrs = @mv_company_code AND anln1 = @mv_asset_no AND anln2 = @mv_sub_no
      INTO @DATA(lv_user).
    IF sy-subrc = 0.
      RAISE EXCEPTION TYPE zcx_ams_change MESSAGE e003(aa)
        WITH mv_company_code |{ mv_asset_no ALPHA = OUT }| |{ mv_sub_no ALPHA = OUT }| lv_user.
    ENDIF.
  ENDMETHOD.

  METHOD change_record.
    DATA ls_anla TYPE anla.
    SELECT SINGLE * FROM anla WHERE bukrs = @mv_company_code AND anln1 = @mv_asset_no AND anln2 = @mv_sub_no INTO @ls_anla.
    IF sy-subrc <> 0.
      RAISE EXCEPTION TYPE zcx_ams_change MESSAGE e001(aa)
        WITH |{ mv_asset_no ALPHA = OUT }| |{ mv_sub_no ALPHA = OUT }| mv_company_code.
    ENDIF.
    mv_asset_class = ls_anla-anlkl.
    take( EXPORTING is_values = is_general is_marks = is_generalx
                    it_names  = VALUE #( ( bapi = `INVENT_NO` sap = `INVNR` ) ( bapi = `SERIAL_NO` sap = `SERNR` ) )
          CHANGING  cs_row    = ls_anla ).
    take( EXPORTING is_values = is_inventory is_marks = is_inventoryx
                    it_names  = VALUE #( ( bapi = `DATE` sap = `IVDAT` ) ( bapi = `NOTE` sap = `INVZU` )
                                         ( bapi = `INCLUDE_IN_LIST` sap = `INKEN` ) )
          CHANGING  cs_row    = ls_anla ).
    MODIFY anla FROM ls_anla.
  ENDMETHOD.

  METHOD change_interval.
    DATA ls_anlz TYPE anlz.
    check_year( is_time-from_date ).
    SELECT SINGLE *
      FROM anlz
      WHERE bukrs = @mv_company_code AND anln1 = @mv_asset_no AND anln2 = @mv_sub_no
        AND adatu <= @is_time-from_date AND bdatu >= @is_time-from_date
      INTO @ls_anlz.
    IF ls_anlz-adatu < is_time-from_date.   " a change in the middle: the old interval ends the day before
      DATA(ls_before) = ls_anlz.
      ls_before-bdatu = is_time-from_date - 1.
      INSERT anlz FROM ls_before.
      ls_anlz-adatu = is_time-from_date.
    ENDIF.
    take( EXPORTING is_values = is_time is_marks = is_timex
                    it_names  = VALUE #( ( bapi = `COSTCENTER` sap = `KOSTL` ) ( bapi = `PLANT` sap = `WERKS` )
                                         ( bapi = `LOCATION` sap = `STORT` ) ( bapi = `ROOM` sap = `RAUMN` )
                                         ( bapi = `PERSON_NO` sap = `PERNR` ) )
          CHANGING  cs_row    = ls_anlz ).
    MODIFY anlz FROM ls_anlz.
  ENDMETHOD.

  METHOD check_year.
    SELECT SINGLE abgja FROM t093b WHERE bukrs = @mv_company_code AND afabe = '01' INTO @DATA(lv_closed_year).
    IF sy-subrc = 0 AND iv_from(4) <= lv_closed_year.
      RAISE EXCEPTION TYPE zcx_ams_change MESSAGE e257(ay).
    ENDIF.
  ENDMETHOD.

  METHOD take.
    LOOP AT it_names INTO DATA(ls_name).
      ASSIGN COMPONENT ls_name-bapi OF STRUCTURE is_marks TO FIELD-SYMBOL(<lv_mark>).
      IF <lv_mark> <> abap_true.
        CONTINUE.
      ENDIF.
      SELECT SINGLE layout
        FROM zams_sim_closed
        WHERE anlkl = @mv_asset_class AND fieldname = @ls_name-sap
        INTO @DATA(lv_layout).
      IF sy-subrc = 0.
        RAISE EXCEPTION TYPE zcx_ams_change MESSAGE e001(aist)
          WITH ls_name-sap |{ mv_asset_no ALPHA = OUT }| |{ mv_sub_no ALPHA = OUT }| lv_layout.
      ENDIF.
      ASSIGN COMPONENT ls_name-bapi OF STRUCTURE is_values TO FIELD-SYMBOL(<lv_value>).
      ASSIGN COMPONENT ls_name-sap OF STRUCTURE cs_row TO FIELD-SYMBOL(<lv_field>).
      <lv_field> = <lv_value>.
    ENDLOOP.
  ENDMETHOD.

  METHOD last_message.
    rs_return = VALUE #( type = sy-msgty id = sy-msgid number = sy-msgno
                         message_v1 = sy-msgv1 message_v2 = sy-msgv2 message_v3 = sy-msgv3 message_v4 = sy-msgv4 ).
    MESSAGE ID sy-msgid TYPE sy-msgty NUMBER sy-msgno WITH sy-msgv1 sy-msgv2 sy-msgv3 sy-msgv4 INTO rs_return-message.
  ENDMETHOD.
ENDCLASS.
