"! One message of AMS: which fields to change, their values in the format of SAP, and where they go in the BAPI.
CLASS zcl_ams_change_message DEFINITION PUBLIC FINAL CREATE PUBLIC.
  PUBLIC SECTION.
    TYPES:
      "! The entity Change. SEGW takes its type from ZAMS_S_CHANGE in SE11: the same fields, types and lengths as here.
      BEGIN OF ty_change,
        message_id   TYPE zams_message-message_id,
        kind         TYPE zams_message-kind,
        company_code TYPE anla-bukrs,
        asset_no     TYPE anla-anln1,
        sub_no       TYPE anla-anln2,
        effective_on TYPE anlz-adatu,
        fields       TYPE c LENGTH 80,      " location,room: an empty room is an order only when its name stands here
        location     TYPE anlz-stort,
        room         TYPE anlz-raumn,
        holder_no    TYPE anlz-pernr,
        tag_no       TYPE anla-invnr,
        serial_no    TYPE anla-sernr,
        counted_on   TYPE anla-ivdat,
        count_note   TYPE anla-invzu,
        test_run     TYPE xfeld,            " X: try it, but write nothing
        done         TYPE xfeld,            " from here on: the answer
        written      TYPE xfeld,            " empty: SAP had these values already
        changed_at   TYPE c LENGTH 19,      " 2027-02-15T15:30:05, clock of the SAP system
      END OF ty_change,
      ty_fields TYPE STANDARD TABLE OF string WITH DEFAULT KEY.
    DATA change TYPE ty_change READ-ONLY.
    "! The same order as one text: LOCATION=WELD;ROOM=W-02;
    DATA new_values TYPE zams_message-new_values READ-ONLY.

    METHODS constructor
      IMPORTING is_change  TYPE ty_change
                it_allowed TYPE ty_fields
      RAISING   zcx_ams_change.
    "! Refuses an ID that did something else before.
    METHODS check_same_work
      IMPORTING is_done TYPE zams_message
      RAISING   zcx_ams_change.
    "! The first field that has another value in SAP, empty when all are equal
    METHODS different_field
      IMPORTING is_asset        TYPE zif_ams_change_sap=>ty_asset
      RETURNING VALUE(rv_field) TYPE string.
    METHODS to_bapi
      RETURNING VALUE(rs_bapi) TYPE zif_ams_change_sap=>ty_bapi.

  PRIVATE SECTION.
    DATA mt_fields TYPE ty_fields.
    METHODS format_like_sap.
    METHODS read_fields
      IMPORTING it_allowed TYPE ty_fields
      RAISING   zcx_ams_change.
ENDCLASS.

CLASS zcl_ams_change_message IMPLEMENTATION.
  METHOD constructor.
    change = is_change.
    CLEAR: change-done, change-written, change-changed_at.   " the caller does not write the answer
    format_like_sap( ).
    read_fields( it_allowed ).
  ENDMETHOD.

  METHOD format_like_sap.
    " The BAPI takes values as the database keeps them, and only values in the same format can be compared.
    change-asset_no   = |{ change-asset_no ALPHA = IN }|.
    change-sub_no     = |{ change-sub_no ALPHA = IN }|.
    change-location   = to_upper( change-location ).
    change-room       = to_upper( change-room ).
    change-tag_no     = to_upper( change-tag_no ).
    change-count_note = to_upper( change-count_note ).
    change-serial_no  = to_upper( change-serial_no ).
    change-serial_no  = |{ change-serial_no ALPHA = IN }|.
  ENDMETHOD.

  METHOD read_fields.
    DATA(lv_missing) = COND string( WHEN change-message_id IS INITIAL   THEN `message_id`
                                    WHEN change-effective_on IS INITIAL THEN `effective_on`
                                    WHEN change-fields IS INITIAL       THEN `fields` ).
    IF lv_missing IS NOT INITIAL.
      RAISE EXCEPTION TYPE zcx_ams_change MESSAGE e001(zams) WITH lv_missing.
    ENDIF.

    SPLIT to_upper( change-fields ) AT `,` INTO TABLE mt_fields.
    LOOP AT mt_fields INTO DATA(lv_field).
      IF NOT line_exists( it_allowed[ table_line = lv_field ] ).
        RAISE EXCEPTION TYPE zcx_ams_change MESSAGE e002(zams) WITH lv_field change-kind.
      ENDIF.
      ASSIGN COMPONENT lv_field OF STRUCTURE change TO FIELD-SYMBOL(<lv_value>).
      new_values = |{ new_values }{ lv_field }={ <lv_value> };|.
    ENDLOOP.
  ENDMETHOD.

  METHOD check_same_work.
    " A new or restored AMS database gives old numbers a second time. Its message must not get the answer of an old one.
    IF is_done-kind         <> change-kind
    OR is_done-company_code <> change-company_code
    OR is_done-asset_no     <> change-asset_no
    OR is_done-sub_no       <> change-sub_no
    OR is_done-effective_on <> change-effective_on
    OR is_done-new_values   <> new_values.
      RAISE EXCEPTION TYPE zcx_ams_change MESSAGE e005(zams)
        WITH change-message_id |{ is_done-asset_no ALPHA = OUT }| |{ is_done-sub_no ALPHA = OUT }|.
    ENDIF.
  ENDMETHOD.

  METHOD different_field.
    LOOP AT mt_fields INTO rv_field.
      ASSIGN COMPONENT rv_field OF STRUCTURE change TO FIELD-SYMBOL(<lv_wanted>).
      ASSIGN COMPONENT rv_field OF STRUCTURE is_asset TO FIELD-SYMBOL(<lv_current>).
      IF <lv_wanted> <> <lv_current>.
        RETURN.
      ENDIF.
    ENDLOOP.
    CLEAR rv_field.
  ENDMETHOD.

  METHOD to_bapi.
    " The only way into the BAPI: a field that is not in this list cannot be changed by AMS.
    LOOP AT mt_fields INTO DATA(lv_field).
      CASE lv_field.
        WHEN `LOCATION`.
          rs_bapi-time-location = change-location.
          rs_bapi-timex-location = abap_true.
        WHEN `ROOM`.
          rs_bapi-time-room = change-room.
          rs_bapi-timex-room = abap_true.
        WHEN `HOLDER_NO`.
          rs_bapi-time-person_no = change-holder_no.
          rs_bapi-timex-person_no = abap_true.
        WHEN `TAG_NO`.
          rs_bapi-general-invent_no = change-tag_no.
          rs_bapi-generalx-invent_no = abap_true.
        WHEN `SERIAL_NO`.
          rs_bapi-general-serial_no = change-serial_no.
          rs_bapi-generalx-serial_no = abap_true.
        WHEN `COUNTED_ON`.
          rs_bapi-inventory-date = change-counted_on.
          rs_bapi-inventoryx-date = abap_true.
        WHEN `COUNT_NOTE`.
          rs_bapi-inventory-note = change-count_note.
          rs_bapi-inventoryx-note = abap_true.
      ENDCASE.
    ENDLOOP.
    IF rs_bapi-timex IS NOT INITIAL.        " these three are kept in intervals and need a first day
      rs_bapi-time-from_date = change-effective_on.
      rs_bapi-timex-from_date = abap_true.
    ENDIF.
  ENDMETHOD.
ENDCLASS.
