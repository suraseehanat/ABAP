REPORT zbcr_exit_list.
*----------------------------------------------------------------------*
* Places where code or rules of the company run inside SAP, read only
*----------------------------------------------------------------------*
TYPES: BEGIN OF ty_line,
         kind   TYPE c LENGTH 16,
         place  TYPE c LENGTH 30,
         name   TYPE c LENGTH 30,
         active TYPE c LENGTH 1,
       END OF ty_line.
DATA gt_line TYPE STANDARD TABLE OF ty_line.

START-OF-SELECTION.
  PERFORM rules_of_fi.
  PERFORM badis.
  PERFORM projects_and_events.

  TRY.
      cl_salv_table=>factory( IMPORTING r_salv_table = DATA(go_table)
                              CHANGING  t_table      = gt_line ).
      go_table->display( ).
    CATCH cx_salv_msg.
      MESSAGE 'List cannot be displayed' TYPE 'E'.
  ENDTRY.

FORM rules_of_fi.
  SELECT bukrs, event, valid, activ FROM t001d
    ORDER BY bukrs, event
    INTO TABLE @DATA(lt_valid).
  LOOP AT lt_valid INTO DATA(ls_valid).
    APPEND VALUE #( kind = 'Validation' place = |{ ls_valid-bukrs } callup { ls_valid-event }|
                    name = ls_valid-valid active = ls_valid-activ ) TO gt_line.
  ENDLOOP.

  SELECT bukrs, event, subst, activ FROM t001q
    ORDER BY bukrs, event
    INTO TABLE @DATA(lt_subst).
  LOOP AT lt_subst INTO DATA(ls_subst).
    APPEND VALUE #( kind = 'Substitution' place = |{ ls_subst-bukrs } callup { ls_subst-event }|
                    name = ls_subst-subst active = ls_subst-activ ) TO gt_line.
  ENDLOOP.
ENDFORM.

FORM badis.
  SELECT e~exit_name, a~imp_name, a~active
    FROM sxc_attr AS a INNER JOIN sxc_exit AS e ON e~imp_name = a~imp_name
    WHERE a~imp_name LIKE 'Z%' OR a~imp_name LIKE 'Y%'
    ORDER BY a~imp_name
    INTO TABLE @DATA(lt_classic).
  LOOP AT lt_classic INTO DATA(ls_classic).
    APPEND VALUE #( kind = 'BAdI, classic' place = ls_classic-exit_name
                    name = ls_classic-imp_name active = ls_classic-active ) TO gt_line.
  ENDLOOP.

  SELECT badi_name, badi_impl, active FROM badiimpl_enh
    WHERE badi_impl LIKE 'Z%' OR badi_impl LIKE 'Y%'
    ORDER BY badi_impl
    INTO TABLE @DATA(lt_new).
  LOOP AT lt_new INTO DATA(ls_new).
    APPEND VALUE #( kind = 'BAdI, new' place = ls_new-badi_name
                    name = ls_new-badi_impl active = ls_new-active ) TO gt_line.
  ENDLOOP.
ENDFORM.

FORM projects_and_events.
  SELECT m~member, p~name, p~status
    FROM modattr AS p INNER JOIN modact AS m ON m~name = p~name
    WHERE m~member <> @space
    ORDER BY p~name, m~member
    INTO TABLE @DATA(lt_project).
  LOOP AT lt_project INTO DATA(ls_project).
    APPEND VALUE #( kind = 'Customer exit' place = ls_project-member
                    name = ls_project-name active = ls_project-status ) TO gt_line.
  ENDLOOP.

  SELECT f~event, f~funct, p~aktiv
    FROM tbe34 AS f INNER JOIN tbe24 AS p ON p~prdkt = f~prdkt
    ORDER BY f~event
    INTO TABLE @DATA(lt_event).
  LOOP AT lt_event INTO DATA(ls_event).
    APPEND VALUE #( kind = 'BTE, event' place = ls_event-event
                    name = ls_event-funct active = ls_event-aktiv ) TO gt_line.
  ENDLOOP.
ENDFORM.
