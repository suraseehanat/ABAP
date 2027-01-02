// Chapter 12 works with everything of chapter 11, plus the creation time of an order and the log of the program.
import { tables as shared } from '../tables.mjs';
import { tables as ch11 } from '../ch11/tables.mjs';

export const tables = {
  ...ch11,
  VBAK: { ...shared.VBAK, fields: `${shared.VBAK.fields}, ERZET TIMS 6` },
  FILENAME: { text: 'Logical file names', key: 'FILEINTERN CHAR 60', fields: 'FILEEXTERN CHAR 60, PATHINTERN CHAR 60' },
  ZSDT_FILE_LOG: { text: 'Orders created from customer files', key: 'KUNNR CHAR 10, BSTKD CHAR 35',
    fields: 'HASH CHAR 40, VBELN CHAR 10, FILENAME CHAR 60, ERDAT DATS 8, ERZET TIMS 6, ERNAM CHAR 12' },
};
