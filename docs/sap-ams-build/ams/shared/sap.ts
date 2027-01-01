// What AMS has to know about SAP to say whether both agree. The daily run, the page of
// an item and the page of a conflict ask here, so they never give different answers.

/** The asset class of assets under construction. They get
 *  their own number and place when they are finished. */
export const UNDER_CONSTRUCTION = '00004000';
/** SAP has room for 18 characters. A longer serial number stays in AMS and is never sent. */
export const SAP_SERIAL = 18;
export const tooLong = (serialNo: string | null | undefined) => (serialNo?.length ?? 0) > SAP_SERIAL;

type Value = string | null | undefined;
/** SAP keeps a serial number in capitals and fills it up with
 *  zeros in front. All other fields are kept as they are. */
const kept = (field: string, v: Value) =>
  field === 'serial_no' ? (v ?? '').toUpperCase().replace(/^0+(?=\d+$)/, '') : v ?? '';
/** The same value of a field, whichever side wrote it down. field: the name of its column. */
export const same = (field: string, a: Value, b: Value) => kept(field, a) === kept(field, b);
/** Is there nothing to do between AMS and SAP? */
export const agree = (field: string, ams: Value, sap: Value) =>
  same(field, ams, sap) || (field === 'serial_no' && tooLong(ams));
