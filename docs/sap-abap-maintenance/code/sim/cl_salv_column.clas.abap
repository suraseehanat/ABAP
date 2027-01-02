CLASS cl_salv_column DEFINITION PUBLIC CREATE PUBLIC.
  PUBLIC SECTION.
    DATA mv_name TYPE string READ-ONLY.
    DATA mv_text TYPE string READ-ONLY.
    METHODS constructor IMPORTING iv_name TYPE string.
    METHODS set_medium_text IMPORTING value TYPE clike.
ENDCLASS.
CLASS cl_salv_column IMPLEMENTATION.
  METHOD constructor.
    mv_name = iv_name.
    mv_text = iv_name.
  ENDMETHOD.
  METHOD set_medium_text.
    mv_text = value.
  ENDMETHOD.
ENDCLASS.
