// USR01, MVKE and T100 are tables. The rest are structures in SAP: here they are built like tables, so each gets an
// extra MANDT, and only the fields that the programs use.
export const tables = {
  USR01: { text: 'User master record (runtime data)', key: 'BNAME CHAR 12', fields: 'DATFM CHAR 1, DCPFM CHAR 1' },
  MVKE: { text: 'Sales Data for Material', key: 'MATNR CHAR 18, VKORG CHAR 4, VTWEG CHAR 2' },
  T100: { text: 'Messages', key: 'SPRSL LANG 1, ARBGB CHAR 20, MSGNR CHAR 3', fields: 'TEXT CHAR 73' },

  BDCDATA: { text: 'Batch input: New table field structure', fields: 'PROGRAM CHAR 40, DYNPRO NUMC 4, DYNBEGIN CHAR 1, FNAM CHAR 132, FVAL CHAR 132' },
  RLGRAP: { text: 'Interface structure for the ABAP/4 File Interface', fields: 'FILENAME CHAR 128' },
  BDCMSGCOLL: { text: 'Collecting messages in the SAP System',
    fields: 'TCODE CHAR 20, DYNAME CHAR 40, DYNUMB CHAR 4, MSGTYP CHAR 1, MSGSPRA LANG 1, MSGID CHAR 20, MSGNR CHAR 3, MSGV1 CHAR 100, MSGV2 CHAR 100, MSGV3 CHAR 100, MSGV4 CHAR 100, FLDNAME CHAR 132' },
  CTU_PARAMS: { text: 'Parameter string for runtime of CALL TRANSACTION USING...',
    fields: 'DISMODE CHAR 1, UPDMODE CHAR 1, CATTMODE CHAR 1, DEFSIZE CHAR 1, RACOMMIT CHAR 1, NOBINPT CHAR 1, NOBIEND CHAR 1' },

  BAPISDHD1: { text: 'Communication Fields: Sales Document Header',
    fields: 'DOC_TYPE CHAR 4, SALES_ORG CHAR 4, DISTR_CHAN CHAR 2, DIVISION CHAR 2, REQ_DATE_H DATS 8, PURCH_NO_C CHAR 35' },
  BAPISDHD1X: { text: 'Checkbox Fields for Sales Document Header',
    fields: 'UPDATEFLAG CHAR 1, DOC_TYPE CHAR 1, SALES_ORG CHAR 1, DISTR_CHAN CHAR 1, DIVISION CHAR 1, REQ_DATE_H CHAR 1, PURCH_NO_C CHAR 1' },
  BAPISDITM: { text: 'Communication Fields: Sales Document Item', fields: 'ITM_NUMBER NUMC 6, MATERIAL CHAR 18' },
  BAPISDITMX: { text: 'Communication Fields: Sales Document Item', fields: 'ITM_NUMBER NUMC 6, UPDATEFLAG CHAR 1, MATERIAL CHAR 1' },
  BAPIPARNR: { text: 'Communications Fields: SD Document Partner: WWW', fields: 'PARTN_ROLE CHAR 2, PARTN_NUMB CHAR 10, ITM_NUMBER NUMC 6' },
  BAPISCHDL: { text: 'Communication Fields for Maintaining SD Doc. Schedule Lines',
    fields: 'ITM_NUMBER NUMC 6, SCHED_LINE NUMC 4, REQ_DATE DATS 8, REQ_QTY QUAN 13.3' },
  BAPISCHDLX: { text: 'Checkbox List for Maintaining Sales Document Schedule Line',
    fields: 'ITM_NUMBER NUMC 6, SCHED_LINE NUMC 4, UPDATEFLAG CHAR 1, REQ_DATE CHAR 1, REQ_QTY CHAR 1' },
  BAPIRET2: { text: 'Return Parameter',
    fields: 'TYPE CHAR 1, ID CHAR 20, NUMBER NUMC 3, MESSAGE CHAR 220, MESSAGE_V1 CHAR 50, MESSAGE_V2 CHAR 50, MESSAGE_V3 CHAR 50, MESSAGE_V4 CHAR 50' },
};
