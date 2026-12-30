import type { Machine } from '../shared/types.ts';

export class ApiError extends Error { }

async function call(path: string, method = 'GET'): Promise<Machine> {
  const res = await fetch(path, { method, signal: AbortSignal.timeout(8000) }).catch(() => { throw new ApiError('offline'); });
  const body = await res.json().catch(() => null);
  if (!res.ok || !body?.itemId) throw new ApiError(body?.error ?? 'server');
  return body;
}
export const getByTag = (tag: string) => call(`/api/tags/${encodeURIComponent(tag)}`);
export const refresh = (itemId: string) => call(`/api/items/${itemId}/refresh`, 'POST');

export const MESSAGE: Record<string, string> = {
  not_ours: 'QR นี้ไม่ใช่ป้ายของบริษัท',
  bad_number: 'เลขป้ายไม่ครบหรือผิดรูปแบบ ตัวอย่าง TC-MC-0012',
  tag_unknown: 'ไม่พบเลขป้ายนี้ในระบบ แจ้งผู้ดูแลพื้นที่',
  camera_denied: 'ยังไม่ได้อนุญาตให้ใช้กล้อง เปิดสิทธิ์ในเบราว์เซอร์ หรือพิมพ์เลขป้าย',
  camera: 'เปิดกล้องไม่ได้ พิมพ์เลขป้ายแทนได้',
  offline: 'ต่อระบบไม่ได้ ลองใหม่เมื่อมีสัญญาณ',
  sap_unreachable: 'SAP ไม่ตอบ ใช้ข้อมูลรอบก่อนไปก่อน แล้วค่อยลองใหม่',
  sap_not_found: 'ไม่มีทะเบียนนี้ใน SAP แจ้งผู้ดูแลระบบ AMS',
  sap_no_location: 'SAP ไม่มีที่ตั้งของวันนี้ แจ้งผู้ดูแลระบบ AMS',
  sap_no_permission: 'AMS ไม่มีสิทธิ์อ่านทะเบียนนี้ แจ้งผู้ดูแลระบบ AMS',
  sap_service: 'บริการของ AMS ใน SAP ไม่พร้อม แจ้งผู้ดูแลระบบ AMS',
  sap_login: 'SAP ไม่รับ user ของ AMS แจ้งผู้ดูแลระบบ AMS',
};
export const text = (e: unknown) => MESSAGE[(e as Error).message] ?? 'ระบบมีปัญหา ลองใหม่อีกครั้ง';
