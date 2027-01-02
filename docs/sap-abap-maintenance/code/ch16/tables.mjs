// Purchase orders and vendors, only the fields ZMMR_LAST_PRICE reads or the story mentions
export const tables = {
  EKKO: { text: 'Purchasing Document Header', key: 'EBELN CHAR 10',
    fields: 'BUKRS CHAR 4, BSTYP CHAR 1, BSART CHAR 4, LOEKZ CHAR 1, AEDAT DATS 8, LIFNR CHAR 10, EKORG CHAR 4, EKGRP CHAR 3, WAERS CUKY 5, BEDAT DATS 8' },
  EKPO: { text: 'Purchasing Document Item', key: 'EBELN CHAR 10, EBELP NUMC 5',
    fields: 'LOEKZ CHAR 1, MATNR CHAR 18, WERKS CHAR 4, MENGE QUAN 13.3, MEINS UNIT 3, BPRME UNIT 3, NETPR CURR 11.2, PEINH DEC 5, NETWR CURR 13.2' },
  LFA1: { text: 'Vendor Master (General Section)', key: 'LIFNR CHAR 10', fields: 'LAND1 CHAR 3, NAME1 CHAR 35' },
};
