// Which message may go to SAP now. The sender asks before it sends, and the pages ask the same to
// say why one still waits. now, today and since are parameters of the statement, for example $1.
export const MINUTE = 60_000;
export const QUARTER = 15 * MINUTE;                   // the sender starts at every quarter of an hour
/** SAP gets one minute for an answer. For ten minutes after a try the message counts as still under way. */
export const UNDER_WAY = 10 * MINUTE;

/** A freeze that has begun and that nobody has released. */
export const isOn = (now: string) => `starts_at <= ${now} and released_at is null`;

/** Must the message older reach SAP before the message o? Otherwise an old place comes after the new
 *  one. A message that was cancelled while it was under way still counts, because SAP may have it. */
export const goesFirst = (today: string, since: string) => `
  (older.company_code, older.asset_no, older.sub_no) = (o.company_code, o.asset_no, o.sub_no)
  and older.message_id < o.message_id
  and ((older.status in ('รอส่ง', 'SAP ไม่รับ') and older.effective_on <= ${today})
       or (older.status = 'ยกเลิก' and older.sent_at > ${since}))`;
