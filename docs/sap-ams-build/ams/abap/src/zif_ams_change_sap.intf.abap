"! What zcl_ams_asset_change needs from SAP: the tables, one right, the BAPI, commit and rollback.
"! Behind this interface a unit test puts an asset of its own, so the rules can be tested without a database.
INTERFACE zif_ams_change_sap PUBLIC.
  TYPES:
    "! The record as it is on one day. The names are those of the change, so both can be compared by name.
    BEGIN OF ty_asset,
      asset_class TYPE anla-anlkl,
      plant       TYPE anlz-werks,
      location    TYPE anlz-stort,
      room        TYPE anlz-raumn,
      holder_no   TYPE anlz-pernr,
      tag_no      TYPE anla-invnr,
      serial_no   TYPE anla-sernr,
      counted_on  TYPE anla-ivdat,
      count_note  TYPE anla-invzu,
      last_from   TYPE anlz-adatu,          " first day of the last interval
    END OF ty_asset,
    "! The parts of BAPI_FIXEDASSET_CHANGE that AMS uses. The X structures say which fields to change.
    BEGIN OF ty_bapi,
      time       TYPE bapi1022_feglg003,
      timex      TYPE bapi1022_feglg003x,
      general    TYPE bapi1022_feglg001,
      generalx   TYPE bapi1022_feglg001x,
      inventory  TYPE bapi1022_feglg011,
      inventoryx TYPE bapi1022_feglg011x,
    END OF ty_bapi.

  METHODS find_message
    IMPORTING iv_message_id     TYPE zams_message-message_id
    RETURNING VALUE(rs_message) TYPE zams_message.
  "! Takes effect with the next commit, together with the asset.
  METHODS add_message IMPORTING is_message TYPE zams_message.
  METHODS remove_message IMPORTING iv_message_id TYPE zams_message-message_id.

  "! Empty when there is no such asset.
  METHODS find_asset
    IMPORTING iv_company_code TYPE anla-bukrs
              iv_asset_no     TYPE anla-anln1
              iv_sub_no       TYPE anla-anln2
              iv_key_date     TYPE anlz-adatu
    RETURNING VALUE(rs_asset) TYPE ty_asset.
  METHODS may_change
    IMPORTING iv_company_code TYPE anla-bukrs
              iv_asset_class  TYPE anla-anlkl
    RETURNING VALUE(rv_yes)   TYPE abap_bool.
  METHODS has_location
    IMPORTING iv_plant      TYPE t499s-werks
              iv_location   TYPE t499s-stand
    RETURNING VALUE(rv_yes) TYPE abap_bool.

  METHODS change_asset
    IMPORTING iv_company_code  TYPE anla-bukrs
              iv_asset_no      TYPE anla-anln1
              iv_sub_no        TYPE anla-anln2
              is_bapi          TYPE ty_bapi
    RETURNING VALUE(rs_return) TYPE bapiret2.
  METHODS commit RETURNING VALUE(rs_return) TYPE bapiret2.
  METHODS rollback.
ENDINTERFACE.
