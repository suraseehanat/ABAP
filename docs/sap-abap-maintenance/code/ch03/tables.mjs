export const tables = {
  EKKO: { text: 'Purchasing Document Header', key: 'EBELN CHAR 10',
    fields: 'BSTYP CHAR 1, BSART CHAR 4, LOEKZ CHAR 1, AEDAT DATS 8, ERNAM CHAR 12, LIFNR CHAR 10, EKORG CHAR 4, EKGRP CHAR 3, WAERS CUKY 5, BEDAT DATS 8' },
  EKPO: { text: 'Purchasing Document Item', key: 'EBELN CHAR 10, EBELP NUMC 5',
    fields: 'LOEKZ CHAR 1, AEDAT DATS 8, TXZ01 CHAR 40, MATNR CHAR 18, WERKS CHAR 4, MENGE QUAN 13.3, MEINS UNIT 3, NETPR CURR 11.2, PEINH DEC 5, NETWR CURR 13.2, ELIKZ CHAR 1' },
  EKET: { text: 'Scheduling Agreement Schedule Lines', key: 'EBELN CHAR 10, EBELP NUMC 5, ETENR NUMC 4', fields: 'EINDT DATS 8, MENGE QUAN 13.3, WEMNG QUAN 13.3' },
  EKBE: { text: 'History per Purchasing Document', key: 'EBELN CHAR 10, EBELP NUMC 5, ZEKKN NUMC 2, VGABE CHAR 1, GJAHR NUMC 4, BELNR CHAR 10, BUZEI NUMC 4',
    fields: 'BEWTP CHAR 1, BWART CHAR 3, BUDAT DATS 8, MENGE QUAN 13.3, SHKZG CHAR 1' },
  LFA1: { text: 'Vendor Master (General Section)', key: 'LIFNR CHAR 10', fields: 'LAND1 CHAR 3, NAME1 CHAR 35' },
};
