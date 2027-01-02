CLASS cl_salv_columns_table DEFINITION PUBLIC CREATE PUBLIC.
  PUBLIC SECTION.
    DATA mt_columns TYPE STANDARD TABLE OF REF TO cl_salv_column WITH DEFAULT KEY READ-ONLY.
    METHODS add IMPORTING iv_name TYPE string.
    METHODS set_optimize.
    METHODS get_column
      IMPORTING columnname   TYPE clike
      RETURNING VALUE(value) TYPE REF TO cl_salv_column
      RAISING   cx_salv_not_found.
ENDCLASS.
CLASS cl_salv_columns_table IMPLEMENTATION.
  METHOD add.
    DATA lo_column TYPE REF TO cl_salv_column.
    CREATE OBJECT lo_column EXPORTING iv_name = iv_name.
    APPEND lo_column TO mt_columns.
  ENDMETHOD.
  METHOD set_optimize.
    RETURN.
  ENDMETHOD.
  METHOD get_column.
    LOOP AT mt_columns INTO value.
      IF value->mv_name = columnname.
        RETURN.
      ENDIF.
    ENDLOOP.
    RAISE EXCEPTION TYPE cx_salv_not_found.
  ENDMETHOD.
ENDCLASS.
