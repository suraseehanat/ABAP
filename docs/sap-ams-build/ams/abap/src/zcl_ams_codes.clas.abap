"! Plants, locations and cost centers with their names. The tables are small, AMS reads them whole and compares.
"! They hold no secrets: the right to call the service (S_SERVICE) is the only check.
CLASS zcl_ams_codes DEFINITION PUBLIC FINAL CREATE PUBLIC.
  PUBLIC SECTION.
    TYPES:
      BEGIN OF ty_plant,
        plant        TYPE t001w-werks,
        company_code TYPE t001k-bukrs,
        name         TYPE t001w-name1,
      END OF ty_plant,
      BEGIN OF ty_location,
        plant    TYPE t499s-werks,
        location TYPE t499s-stand,
        name     TYPE t499s-ktext,
      END OF ty_location,
      BEGIN OF ty_cost_center,
        controlling_area TYPE csks-kokrs,
        cost_center      TYPE csks-kostl,
        valid_to         TYPE csks-datbi,
        valid_from       TYPE csks-datab,
        name             TYPE cskt-ktext,
      END OF ty_cost_center,
      ty_plants       TYPE STANDARD TABLE OF ty_plant WITH DEFAULT KEY,
      ty_locations    TYPE STANDARD TABLE OF ty_location WITH DEFAULT KEY,
      ty_cost_centers TYPE STANDARD TABLE OF ty_cost_center WITH DEFAULT KEY.
    METHODS plants RETURNING VALUE(rt_plants) TYPE ty_plants.
    METHODS locations RETURNING VALUE(rt_locations) TYPE ty_locations.
    METHODS cost_centers RETURNING VALUE(rt_cost_centers) TYPE ty_cost_centers.
ENDCLASS.

CLASS zcl_ams_codes IMPLEMENTATION.
  METHOD plants.
    " A plant knows its valuation area, and the valuation area knows the company.
    SELECT w~werks AS plant, k~bukrs AS company_code, w~name1 AS name
      FROM t001w AS w
      INNER JOIN t001k AS k ON k~bwkey = w~bwkey
      ORDER BY w~werks
      INTO TABLE @rt_plants.
  ENDMETHOD.

  METHOD locations.
    SELECT werks AS plant, stand AS location, ktext AS name
      FROM t499s
      ORDER BY werks, stand
      INTO TABLE @rt_locations.
  ENDMETHOD.

  METHOD cost_centers.
    " One number can have several rows, one after the other in time. AMS picks the one that covers its day.
    SELECT c~kokrs AS controlling_area, c~kostl AS cost_center, c~datbi AS valid_to, c~datab AS valid_from,
           t~ktext AS name
      FROM csks AS c
      LEFT OUTER JOIN cskt AS t ON  t~kokrs = c~kokrs
                                AND t~kostl = c~kostl
                                AND t~datbi = c~datbi
                                AND t~spras = @sy-langu
      ORDER BY c~kokrs, c~kostl, c~datbi
      INTO TABLE @rt_cost_centers.
    LOOP AT rt_cost_centers ASSIGNING FIELD-SYMBOL(<ls_cost_center>) WHERE name IS INITIAL.
      <ls_cost_center>-name = <ls_cost_center>-cost_center.      " no text in the language of this user
    ENDLOOP.
  ENDMETHOD.
ENDCLASS.
