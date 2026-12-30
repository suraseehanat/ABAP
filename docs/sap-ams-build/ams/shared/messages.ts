// The words for every code the server can answer. A message says what happened and what the user can do.
export const MESSAGES: Record<string, string> = {
  offline: 'ต่อระบบไม่ได้ ลองใหม่เมื่อมีสัญญาณ',
  server: 'ระบบมีปัญหา ลองใหม่อีกครั้ง ถ้ายังไม่ได้ แจ้งผู้ดูแลระบบ AMS',
  login_needed: 'หมดเวลาแล้ว ล็อกอินใหม่',
  login_failed: 'ชื่อผู้ใช้หรือรหัสผ่านไม่ถูกต้อง',
  no_right: 'บทบาทของคุณทำรายการนี้ไม่ได้',
  not_ours: 'QR นี้ไม่ใช่ป้ายของบริษัท',
  bad_number: 'เลขป้ายไม่ครบหรือผิดรูปแบบ ตัวอย่าง TC-MC-0012',
  tag_unknown: 'ไม่พบเลขป้ายนี้ในระบบ แจ้งผู้ดูแลพื้นที่',
  tag_reserved: 'เลขนี้จองไว้แล้ว แต่ยังไม่มีใครรับของเข้า AMS แจ้งผู้ดูแลพื้นที่',
  tag_closed: 'เลขนี้ปิดไปแล้ว ของชิ้นนี้ไม่ควรมีป้ายนี้ แจ้งผู้ดูแลพื้นที่',
  camera_denied: 'ยังไม่ได้อนุญาตให้ใช้กล้อง เปิดสิทธิ์ในเบราว์เซอร์ หรือพิมพ์เลขป้าย',
  camera: 'เปิดกล้องไม่ได้ พิมพ์เลขป้ายแทนได้',
  bad_file: 'ไฟล์นี้ใช้ไม่ได้ ใช้รูปถ่ายหรือ PDF',
  too_big: 'ไฟล์ใหญ่เกินไป ถ่ายใหม่หรือย่อก่อน',
  sap_unreachable: 'SAP ไม่ตอบ ใช้ข้อมูลรอบก่อนไปก่อน แล้วค่อยลองใหม่',
  sap_not_found: 'ไม่มีทะเบียนนี้ใน SAP แจ้งผู้ดูแลระบบ AMS',
  sap_no_location: 'SAP ไม่มีที่ตั้งของวันนี้ แจ้งผู้ดูแลระบบ AMS',
  sap_no_permission: 'AMS ไม่มีสิทธิ์อ่านทะเบียนนี้ แจ้งผู้ดูแลระบบ AMS',
  sap_service: 'บริการของ AMS ใน SAP ไม่พร้อม แจ้งผู้ดูแลระบบ AMS',
  sap_login: 'SAP ไม่รับ user ของ AMS แจ้งผู้ดูแลระบบ AMS',
};
export const say = (code: string) => MESSAGES[code] ?? MESSAGES.server;
