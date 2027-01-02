CLASS cl_salv_table DEFINITION PUBLIC CREATE PUBLIC.
* Simulation only: writes the list as text instead of an ALV grid
  PUBLIC SECTION.
    CLASS-METHODS factory
      EXPORTING r_salv_table TYPE REF TO cl_salv_table
      CHANGING  t_table      TYPE STANDARD TABLE
      RAISING   cx_salv_msg.
    METHODS get_functions RETURNING VALUE(value) TYPE REF TO cl_salv_functions_list.
    METHODS get_columns RETURNING VALUE(value) TYPE REF TO cl_salv_columns_table.
    METHODS get_layout RETURNING VALUE(value) TYPE REF TO cl_salv_layout.
    METHODS display.
  PRIVATE SECTION.
    DATA mo_columns TYPE REF TO cl_salv_columns_table.
    DATA mr_table TYPE REF TO data.
ENDCLASS.
CLASS cl_salv_table IMPLEMENTATION.
  METHOD factory.
    DATA lo_table TYPE REF TO cl_abap_tabledescr.
    DATA lo_row TYPE REF TO cl_abap_structdescr.
    DATA ls_component TYPE abap_compdescr.
    CREATE OBJECT r_salv_table.
    CREATE OBJECT r_salv_table->mo_columns.
    GET REFERENCE OF t_table INTO r_salv_table->mr_table.
    lo_table ?= cl_abap_typedescr=>describe_by_data( t_table ).
    lo_row ?= lo_table->get_table_line_type( ).
    LOOP AT lo_row->components INTO ls_component.
      r_salv_table->mo_columns->add( |{ ls_component-name }| ).
    ENDLOOP.
  ENDMETHOD.
  METHOD get_functions.
    CREATE OBJECT value.
  ENDMETHOD.
  METHOD get_columns.
    value = mo_columns.
  ENDMETHOD.
  METHOD get_layout.
    CREATE OBJECT value.
  ENDMETHOD.
  METHOD display.
    FIELD-SYMBOLS <lt_table> TYPE STANDARD TABLE.
    FIELD-SYMBOLS <ls_row> TYPE any.
    FIELD-SYMBOLS <lv_cell> TYPE any.
    DATA lo_column TYPE REF TO cl_salv_column.
    DATA lv_line TYPE string.
    LOOP AT mo_columns->mt_columns INTO lo_column.
      lv_line = |{ lv_line }{ lo_column->mv_text }\||.
    ENDLOOP.
    WRITE / lv_line.
    ASSIGN mr_table->* TO <lt_table>.
    LOOP AT <lt_table> ASSIGNING <ls_row>.
      CLEAR lv_line.
      LOOP AT mo_columns->mt_columns INTO lo_column.
        ASSIGN COMPONENT lo_column->mv_name OF STRUCTURE <ls_row> TO <lv_cell>.
        lv_line = |{ lv_line }{ <lv_cell> }\||.
      ENDLOOP.
      WRITE / lv_line.
    ENDLOOP.
  ENDMETHOD.
ENDCLASS.
