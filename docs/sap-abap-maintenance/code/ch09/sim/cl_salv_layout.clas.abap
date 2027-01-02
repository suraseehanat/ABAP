CLASS cl_salv_layout DEFINITION PUBLIC CREATE PUBLIC.
* Simulation only: takes the settings and does nothing with them
  PUBLIC SECTION.
    METHODS set_key IMPORTING value TYPE salv_s_layout_key.
    METHODS set_save_restriction IMPORTING value TYPE i OPTIONAL.
ENDCLASS.
CLASS cl_salv_layout IMPLEMENTATION.
  METHOD set_key.
    RETURN.
  ENDMETHOD.
  METHOD set_save_restriction.
    RETURN.
  ENDMETHOD.
ENDCLASS.
