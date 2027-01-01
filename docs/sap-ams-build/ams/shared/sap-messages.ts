// What an answer of SAP means, in Thai: what has happened, what to do next, who
// has to do it, and what the sender does. The key is message class and number.
// A text of SAP is never compared, it changes with the language of the login.
export interface Meaning {
  what: string; next: string; who: string;
  /** again: by itself in the next round. stop: every other message would fail as
   *  well, so somebody has to release the queue. person: repair, then send again.
   *  anew: SAP will never take this one, it needs another day or another number. */
  then: 'again' | 'stop' | 'person' | 'anew';
  /** With anew: only the number is wrong, so nobody has to choose a day. */
  sameDay?: true;
}
const ACCOUNTING = 'บัญชีสินทรัพย์', ADMIN = 'ผู้ดูแลระบบ AMS', RIGHTS = 'ทีมสิทธิ์ของ SAP', PROGRAM = 'ทีมที่ดูแลโปรแกรม AMS';

const CLOSED_YEAR: Meaning = {
  what: 'วันที่มีผลอยู่ในปีที่ปิดแล้ว', who: ACCOUNTING, then: 'anew',
  next: 'ให้บัญชีเลือกวันที่ที่จะใช้ใน SAP แล้วส่งใหม่ด้วยวันที่นั้น',
};
const NO_RIGHT: Meaning = {
  what: 'user ของ AMS ไม่มีสิทธิ์แก้ทะเบียนใน SAP', who: RIGHTS, then: 'stop',
  next: 'ให้ทีมสิทธิ์เพิ่มสิทธิ์ให้ AMSRFC01 แล้วปลดงดส่ง',
};
/** S_SERVICE: SAP Gateway refuses before our ABAP is asked. */
const NO_SERVICE: Meaning = {
  what: 'AMSRFC01 ไม่มีสิทธิ์เรียกบริการของ AMS ใน SAP', who: RIGHTS, then: 'stop',
  next: 'ให้ทีมสิทธิ์เพิ่ม S_SERVICE ของบริการที่มีชื่อในข้อความเต็มให้ AMSRFC01 แล้วปลดงดส่ง',
};
const OUR_FAULT: Meaning = {
  what: 'AMS ส่งข้อมูลผิดรูปแบบ', who: PROGRAM, then: 'person', next: 'ส่งข้อความเต็มให้ทีมที่ดูแลโปรแกรม แก้แล้วจึงส่งซ้ำ',
};
/** The answer did not come from our program in SAP: it is switched
 *  off, it broke down, or something in between answered. */
const SERVICE: Meaning = {
  what: 'บริการของ AMS ใน SAP ไม่พร้อม', who: 'ทีม ABAP', then: 'again',
  next: 'ระบบลองส่งเองทุกรอบ ถ้าเกินหนึ่งชั่วโมงแล้วยังไม่ผ่าน ส่งข้อความเต็มให้ทีม ABAP',
};
const MEANING: Record<string, Meaning> = {
  'AA 001': {
    what: 'ไม่มีเลขสินทรัพย์นี้ในบริษัทนี้', who: ACCOUNTING, then: 'person',
    next: 'ดูว่าทะเบียนถูกลบ หรือของชิ้นนี้ผูกกับเลขผิด',
  },
  'AA 003': {
    what: 'มีคนเปิดทะเบียนใบนี้ค้างไว้ใน SAP', who: ADMIN, then: 'again',
    next: 'โทรหาคนที่มีชื่อในข้อความเต็มให้ปิดจอ แล้วส่งซ้ำ',
  },
  'AA 048': NO_RIGHT,
  '/IWFND/CM_CONSUMER 101': NO_SERVICE,
  '00 058': {
    what: 'ไม่มีที่ตั้งนี้ใน plant ของทะเบียน', who: ACCOUNTING, then: 'person',
    next: 'ถ้าของย้ายข้าม plant ให้บัญชีแก้ plant ใน SAP ก่อน ถ้าไม่ใช่ ให้ทีม SAP เพิ่มรหัสที่ตั้ง แล้วส่งซ้ำ',
  },
  'AY 257': CLOSED_YEAR,
  'AIST 001': {
    what: 'ช่องนี้แก้ไม่ได้ใน asset class นี้', who: 'ทีม config ของ SAP', then: 'person',
    next: 'ให้ทีม config เปิดช่องก่อน แล้วส่งซ้ำ',
  },
  'ZAMS 001': OUR_FAULT, 'ZAMS 002': OUR_FAULT, 'ZAMS 008': OUR_FAULT,
  'ZAMS 003': {
    // another day would leave a wrong place in between, and a day after today cannot be sent
    what: 'SAP มีช่วงที่ตั้งที่เริ่มหลังวันที่นี้แล้ว', who: ACCOUNTING, then: 'person',
    next: 'ถ้าค่าของ AMS ถูก ให้บัญชีแก้ทุกช่วงตั้งแต่วันที่มีผลใน AS02 ให้เป็นค่าที่ส่ง แล้วส่งซ้ำ'
      + ' ถ้าค่าใน SAP ถูก ให้ยกเลิกรายการ',
  },
  'ZAMS 004': {
    what: 'SAP ตอบรับ แต่อ่านซ้ำแล้วค่าไม่เปลี่ยน', who: 'ทีม SAP', then: 'person',
    next: 'ให้ทีม SAP ดูว่าช่องนี้ถูกปิดไว้หรือไม่ แล้วส่งซ้ำ',
  },
  'ZAMS 005': {
    what: 'เลขรายการนี้เคยใช้กับการแก้ครั้งอื่นแล้ว', who: ADMIN, then: 'anew', sameDay: true,
    next: 'ส่งใหม่ให้ได้เลขรายการใหม่ วันที่มีผลใช้วันเดิม',
  },
  // what AMS finds out by itself, SAP has not said anything
  no_answer: {
    what: 'SAP ไม่ตอบ จึงยังไม่รู้ว่าบันทึกแล้วหรือยัง', who: ADMIN, then: 'again',
    next: 'ระบบส่งเลขรายการเดิมอีกครั้งในรอบถัดไป SAP จึงไม่บันทึกซ้ำ',
  },
  login: {
    what: 'SAP ไม่รับการล็อกอินของ AMS', who: RIGHTS, then: 'stop',
    next: 'ให้ทีมสิทธิ์ตรวจ user AMSRFC01 จากนั้นเริ่ม AMS ใหม่ แล้วปลดงดส่ง',
  },
  service: SERVICE,
  closed_year: CLOSED_YEAR,
};
const UNKNOWN: Meaning = {
  what: 'SAP ไม่รับ และ AMS ยังไม่มีคำแปลของข้อความนี้', who: ADMIN, then: 'person',
  next: 'ส่งข้อความเต็มให้ทีม SAP แก้ต้นเหตุ แล้วส่งซ้ำ',
};

/** code: "AA 003", or one of our own words. A message of SAP
 *  Gateway itself (/IWFND/...) means that our program never ran. */
export const meaningOf = (code: string): Meaning => MEANING[code] ?? (code.startsWith('/IW') ? SERVICE : UNKNOWN);
export const isKnown = (code: string) => meaningOf(code) !== UNKNOWN;
/** The code of the last answer. Without a message of SAP it stands
 *  at the front of the text: "no_answer: ECONNRESET ..." */
export const codeOf = (sapMsg: string | null, lastError: string | null) => sapMsg ?? lastError?.split(':')[0] ?? '';
