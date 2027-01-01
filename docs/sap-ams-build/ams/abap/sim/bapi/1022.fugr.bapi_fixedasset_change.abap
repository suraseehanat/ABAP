FUNCTION bapi_fixedasset_change.
*"----------------------------------------------------------------------
*"*"Local Interface: simulation of the SAP function, cut down to the groups that AMS uses
*"  IMPORTING
*"     VALUE(COMPANYCODE) LIKE  BAPI1022_1-COMP_CODE
*"     VALUE(ASSET) LIKE  BAPI1022_1-ASSETMAINO
*"     VALUE(SUBNUMBER) LIKE  BAPI1022_1-ASSETSUBNO
*"     VALUE(GENERALDATA) LIKE  BAPI1022_FEGLG001 OPTIONAL
*"     VALUE(GENERALDATAX) LIKE  BAPI1022_FEGLG001X OPTIONAL
*"     VALUE(INVENTORY) LIKE  BAPI1022_FEGLG011 OPTIONAL
*"     VALUE(INVENTORYX) LIKE  BAPI1022_FEGLG011X OPTIONAL
*"     VALUE(TIMEDEPENDENTDATA) LIKE  BAPI1022_FEGLG003 OPTIONAL
*"     VALUE(TIMEDEPENDENTDATAX) LIKE  BAPI1022_FEGLG003X OPTIONAL
*"  EXPORTING
*"     VALUE(RETURN) LIKE  BAPIRET2
*"----------------------------------------------------------------------
  DATA(lo_as02) = NEW zcl_ams_sim_as02( iv_company_code = companycode iv_asset_no = asset iv_sub_no = subnumber ).
  return = lo_as02->change( is_general = generaldata        is_generalx = generaldatax
                            is_inventory = inventory        is_inventoryx = inventoryx
                            is_time = timedependentdata     is_timex = timedependentdatax ).
ENDFUNCTION.
