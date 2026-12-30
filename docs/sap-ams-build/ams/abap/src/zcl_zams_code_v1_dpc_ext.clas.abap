CLASS zcl_zams_code_v1_dpc_ext DEFINITION PUBLIC INHERITING FROM zcl_zams_code_v1_dpc CREATE PUBLIC.
  PROTECTED SECTION.
    METHODS plantset_get_entityset REDEFINITION.
    METHODS locationset_get_entityset REDEFINITION.
    METHODS costcenterset_get_entityset REDEFINITION.
ENDCLASS.

CLASS zcl_zams_code_v1_dpc_ext IMPLEMENTATION.
  METHOD plantset_get_entityset.
    et_entityset = CORRESPONDING #( NEW zcl_ams_codes( )->plants( ) ).
  ENDMETHOD.

  METHOD locationset_get_entityset.
    et_entityset = CORRESPONDING #( NEW zcl_ams_codes( )->locations( ) ).
  ENDMETHOD.

  METHOD costcenterset_get_entityset.
    et_entityset = CORRESPONDING #( NEW zcl_ams_codes( )->cost_centers( ) ).
  ENDMETHOD.
ENDCLASS.
