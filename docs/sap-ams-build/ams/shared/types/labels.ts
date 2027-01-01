// Tag numbers and their labels.
export const TAG_GROUPS: Record<string, string> = {
  MC: 'เครื่องจักร', IT: 'คอมพิวเตอร์และอุปกรณ์', FN: 'เฟอร์นิเจอร์', VH: 'ยานพาหนะ', BD: 'อาคาร',
};
export type PrintReason = 'ใบแรก' | 'ไหม้' | 'หลุด';
/** One tag number with its newest copy. name is empty until the thing itself is in AMS. */
export interface TagRow {
  tagNo: string; reservedFor: string; closedOn: string | null; closedReason: string | null;
  itemId: string | null; name: string | null; location: string | null; room: string | null;
  // only whether there is one: the user has to read it from the machine
  hasSerial: boolean;
  copyNo: number; reason: PrintReason | null; printedAt: string | null; photoOn: string | null;
  print: 'first' | 'again' | null;                    // what this user may print now, 'again' = the copy he made today
  close: boolean;                                     // may this user close the number? Only one without a thing
}
/** Kinds of photos in ams_file. A label counts as stuck on
 *  when there is a photo of it, not when it was printed. */
export const LABEL_PHOTO = { old: 'รูปป้ายเก่า', stuck: 'รูปป้าย' };
