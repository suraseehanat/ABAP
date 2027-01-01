FUNCTION z_ams_message_add.
*"----------------------------------------------------------------------
*"*"Update Function Module:
*"
*"*"Local Interface:
*"  IMPORTING
*"     VALUE(IS_MESSAGE) TYPE  ZAMS_MESSAGE
*"----------------------------------------------------------------------
  INSERT zams_message FROM is_message.
  IF sy-subrc <> 0.
    MESSAGE a007(zams) WITH is_message-message_id.   " ends the update: the change of the asset is not written either
  ENDIF.
ENDFUNCTION.
