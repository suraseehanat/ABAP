PROGRAM zggbr000.
*---------------------------------------------------------------------*
* Exits for the validations of the company, copy of RGGBR000
* GCX2, application area GBLR
*---------------------------------------------------------------------*
INCLUDE fgbbgd00.

TABLES: bkpf, bseg.

*---------------------------------------------------------------------*
* Exits that GGB0 offers
*---------------------------------------------------------------------*
FORM get_exit_titles TABLES etab.
  DATA: BEGIN OF exits OCCURS 50,
          name(5)   TYPE c,
          param     LIKE c_exit_param_none,
          title(60) TYPE c,
        END OF exits.

  exits-name  = 'U901'.
  exits-param = c_exit_param_none.
  exits-title = 'Marketing freight needs an internal order'.
  APPEND exits.

  REFRESH etab.
  LOOP AT exits.
    etab = exits.
    APPEND etab.
  ENDLOOP.
ENDFORM.

*---------------------------------------------------------------------*
* U901 Freight of cost center 1050 needs an internal order, all year
FORM u901 USING b_result.
  b_result = b_true.
  CHECK bseg-kostl = '0000001050'.

  IF bseg-aufnr IS INITIAL.
    b_result = b_false.
  ENDIF.
ENDFORM.

INCLUDE zggbr000_t99.
