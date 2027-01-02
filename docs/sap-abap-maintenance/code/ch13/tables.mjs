// The tables that the exits and the list of chapter 13 read, cut down. The ones without a client in SAP get one here.
export const tables = {
  BKPF: { text: 'Accounting Document Header', key: 'BUKRS CHAR 4, BELNR CHAR 10, GJAHR NUMC 4', fields: 'BLART CHAR 2, BUDAT DATS 8, MONAT NUMC 2, TCODE CHAR 20' },
  BSEG: { text: 'Accounting Document Segment', key: 'BUKRS CHAR 4, BELNR CHAR 10, GJAHR NUMC 4, BUZEI NUMC 3', fields: 'HKONT CHAR 10, KOSTL CHAR 10, AUFNR CHAR 12' },
  RBKP: { text: 'Document Header: Invoice Receipt', key: 'BELNR CHAR 10, GJAHR NUMC 4', fields: 'BUKRS CHAR 4, LIFNR CHAR 10, WAERS CUKY 5, RMWWR CURR 13.2, XRECH CHAR 1, BKTXT CHAR 25' },
  T001D: { text: 'Validation of Accounting Documents', key: 'BUKRS CHAR 4, EVENT NUMC 4', fields: 'VALID CHAR 7, ACTIV NUMC 1' },
  T001Q: { text: 'Substitution in Accounting Documents', key: 'BUKRS CHAR 4, EVENT NUMC 4', fields: 'SUBST CHAR 7, ACTIV NUMC 1' },
  SXC_ATTR: { text: 'Exit: Implementation side: Attributes', key: 'IMP_NAME CHAR 20', fields: 'ACTIVE CHAR 1' },
  SXC_EXIT: { text: 'Exit: Implementation side: Assignment', key: 'IMP_NAME CHAR 20, EXIT_NAME CHAR 20' },
  BADIIMPL_ENH: { text: 'Implementation Active/Inactive Runtime Table', key: 'ENHNAME CHAR 30, BADI_IMPL CHAR 30', fields: 'ACTIVE CHAR 1, BADI_NAME CHAR 30' },
  MODATTR: { text: 'Attributes of Extension Projects', key: 'NAME CHAR 8', fields: 'STATUS CHAR 1' },
  MODACT: { text: 'Modifications', key: 'NAME CHAR 8, TYP CHAR 1, MEMBER CHAR 100' },
  TBE24: { text: 'Customer Products', key: 'PRDKT CHAR 8', fields: 'AKTIV CHAR 1' },
  TBE34: { text: 'Publish&Subscribe BTE: Customer Enhancements', key: 'EVENT CHAR 8, PRDKT CHAR 8', fields: 'FUNCT CHAR 30' },
};
