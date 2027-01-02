export const tables = {
  AFKO: { text: 'Order Header Data PP Orders', key: 'AUFNR CHAR 12', fields: 'GSTRP DATS 8, GAMNG QUAN 13.3, GMEIN UNIT 3, IGMNG QUAN 13.3' },
  AFPO: { text: 'Order item', key: 'AUFNR CHAR 12, POSNR NUMC 4', fields: 'MATNR CHAR 18, DWERK CHAR 4' },
  AFRU: { text: 'Order Confirmations', key: 'RUECK NUMC 10, RMZHL NUMC 8',
    fields: 'ERSDA DATS 8, ERZET TIMS 6, BUDAT DATS 8, AUFNR CHAR 12, VORNR CHAR 4, MEINH UNIT 3, LMNGA QUAN 13.3, XMNGA QUAN 13.3, GRUND CHAR 4, LTXA1 CHAR 40, STOKZ CHAR 1, STZHL NUMC 8' },
};
