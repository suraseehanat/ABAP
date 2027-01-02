// The cut down tables of the simulation, shared by all chapters. A chapter adds its own in chNN/tables.mjs.
// Name, type and length of every field are those of the real table (SE11, sapds.py tabl NAME); Z tables belong to the
// sample company. MANDT is added to the key by itself. Types: CHAR NUMC DATS TIMS CURR QUAN DEC INT4 UNIT CUKY LANG.
const LINE = {
  key: 'BUKRS CHAR 4, KUNNR CHAR 10, UMSKS CHAR 1, UMSKZ CHAR 1, AUGDT DATS 8, AUGBL CHAR 10, ZUONR CHAR 18, GJAHR NUMC 4, BELNR CHAR 10, BUZEI NUMC 3',
  fields: 'BUDAT DATS 8, BLDAT DATS 8, CPUDT DATS 8, WAERS CUKY 5, XBLNR CHAR 16, BLART CHAR 2, MONAT NUMC 2, BSCHL CHAR 2, SHKZG CHAR 1, DMBTR CURR 13.2, WRBTR CURR 13.2, '
    + 'SGTXT CHAR 50, ZFBDT DATS 8, ZTERM CHAR 4, ZBD1T DEC 3, ZBD2T DEC 3, ZBD3T DEC 3, REBZG CHAR 10, REBZJ NUMC 4, REBZZ NUMC 3, HKONT CHAR 10',
};

export const tables = {
  BSID: { text: 'Accounting: Secondary Index for Customers', ...LINE },
  BSAD: { text: 'Accounting: Secondary Index for Customers (Cleared Items)', ...LINE },
  KNA1: { text: 'General Data in Customer Master', key: 'KUNNR CHAR 10', fields: 'LAND1 CHAR 3, NAME1 CHAR 35, ORT01 CHAR 35, STCD3 CHAR 18' },
  VBAK: { text: 'Sales Document: Header Data', key: 'VBELN CHAR 10',
    fields: 'ERDAT DATS 8, ERNAM CHAR 12, AUDAT DATS 8, VBTYP CHAR 1, AUART CHAR 4, LIFSK CHAR 2, NETWR CURR 15.2, WAERK CUKY 5, VKORG CHAR 4, VTWEG CHAR 2, SPART CHAR 2, VDATU DATS 8, BSTNK CHAR 20, KUNNR CHAR 10' },
  VBAP: { text: 'Sales Document: Item Data', key: 'VBELN CHAR 10, POSNR NUMC 6',
    fields: 'MATNR CHAR 18, ARKTX CHAR 40, PSTYV CHAR 4, ABGRU CHAR 2, NETWR CURR 15.2, WAERK CUKY 5, KWMENG QUAN 15.3, VRKME UNIT 3, NETPR CURR 11.2, WERKS CHAR 4, LGORT CHAR 4' },
  VBEP: { text: 'Sales Document: Schedule Line Data', key: 'VBELN CHAR 10, POSNR NUMC 6, ETENR NUMC 4',
    fields: 'EDATU DATS 8, WMENG QUAN 13.3, BMENG QUAN 13.3, VRKME UNIT 3' },
  VBUP: { text: 'Sales Document: Item Status', key: 'VBELN CHAR 10, POSNR NUMC 6', fields: 'LFSTA CHAR 1, GBSTA CHAR 1' },
  LIPS: { text: 'SD document: Delivery: Item data', key: 'VBELN CHAR 10, POSNR NUMC 6',
    fields: 'ERDAT DATS 8, MATNR CHAR 18, WERKS CHAR 4, LGORT CHAR 4, LFIMG QUAN 13.3, VRKME UNIT 3, VGBEL CHAR 10, VGPOS NUMC 6' },
  MAKT: { text: 'Material Descriptions', key: 'MATNR CHAR 18, SPRAS LANG 1', fields: 'MAKTX CHAR 40' },
};
