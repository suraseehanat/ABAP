"! Simulation only: fills the cut-down ANLA and ANLZ. Never create this class in an SAP system.
CLASS zcl_ams_sim_data DEFINITION PUBLIC FINAL CREATE PUBLIC.
  PUBLIC SECTION.
    CLASS-METHODS fill.
ENDCLASS.

CLASS zcl_ams_sim_data IMPLEMENTATION.
  METHOD fill.
    DATA ls_anla TYPE anla.
    DATA ls_anlz TYPE anlz.
    DELETE FROM anla WHERE bukrs = '1000'.
    DELETE FROM anlz WHERE bukrs = '1000'.

    ls_anla-bukrs = '1000'.
    ls_anla-anln1 = '000000200012'.
    ls_anla-anln2 = '0000'.
    ls_anla-anlkl = '00002000'.
    ls_anla-txt50 = 'Spot welding machine 35 kVA'.
    ls_anla-invnr = 'TC-MC-0012'.
    ls_anla-sernr = 'SW35-2611-078'.
    INSERT anla FROM ls_anla.

    ls_anlz-bukrs = '1000'.
    ls_anlz-anln1 = '000000200012'.
    ls_anlz-anln2 = '0000'.
    ls_anlz-kostl = '0000001010'.
    ls_anlz-werks = '1000'.
    ls_anlz-stort = 'WELD'.
    ls_anlz-adatu = '19000101'.
    ls_anlz-bdatu = '20270214'.
    ls_anlz-raumn = 'W-01'.
    INSERT anlz FROM ls_anlz.
    ls_anlz-adatu = '20270215'.
    ls_anlz-bdatu = '99991231'.
    ls_anlz-raumn = 'W-02'.
    INSERT anlz FROM ls_anlz.

    CLEAR ls_anla.
    ls_anla-bukrs = '1000'.
    ls_anla-anln1 = '000000200013'.
    ls_anla-anln2 = '0000'.
    ls_anla-anlkl = '00002000'.
    ls_anla-txt50 = 'Air compressor 15 kW'.
    ls_anla-invnr = 'TC-MC-0014'.
    INSERT anla FROM ls_anla.
    CLEAR ls_anlz.
    ls_anlz-bukrs = '1000'.
    ls_anlz-anln1 = '000000200013'.
    ls_anlz-anln2 = '0000'.
    ls_anlz-kostl = '0000001010'.
    ls_anlz-werks = '1000'.
    ls_anlz-stort = 'WELD'.
    ls_anlz-raumn = 'W-01'.
    ls_anlz-adatu = '19000101'.
    ls_anlz-bdatu = '99991231'.
    INSERT anlz FROM ls_anlz.
  ENDMETHOD.
ENDCLASS.
