import { Button } from '@ui5/webcomponents-react';
import { shouldInstall } from '../../offline/app.ts';
import { clockWrong } from '../../offline/list.ts';
import { Strip, time } from '../../ui.tsx';
import type { ListOnPhone } from './kept.ts';

/** The list on this phone, and all that would go wrong in the hall and can still be put right here, where there is a network. */
export function Loaded({ list, busy, error, load }: ListOnPhone) {
  const wrong = list ? clockWrong(list) : 0;
  const state = list ? `รายการในโทรศัพท์ ${list.items.length} ชิ้น โหลดเมื่อ ${time(list.serverTime)}`
    : busy ? 'กำลังโหลดรายการลงโทรศัพท์' : 'ยังไม่มีรายการในโทรศัพท์';
  return <section className="count-round">
    {error && <Strip design="Negative">{error}</Strip>}
    <div className="count-loaded">
      <p>{state}</p>
      <Button design="Transparent" disabled={busy} onClick={load}>{list ? 'โหลดใหม่' : 'โหลดรายการ'}</Button>
    </div>
    {wrong > 0 && <Strip design="Critical">
      นาฬิกาโทรศัพท์ต่างจากระบบ {howLong(wrong)} ตั้งเวลาเป็นแบบอัตโนมัติแล้วกดโหลดใหม่ก่อนเริ่มนับ
    </Strip>}
    {list && shouldInstall(list.stays) && <Strip>
      ก่อนเริ่มนับ เพิ่ม AMS ไปยังหน้าจอโฮม แล้วเปิดจากไอคอนนั้น
      ถ้าเปิดในเบราว์เซอร์ รายการที่ยังไม่ได้ส่งอาจถูกลบ
    </Strip>}
  </section>;
}
const howLong = (minutes: number) => minutes < 120 ? `${minutes} นาที`
  : minutes < 48 * 60 ? `${Math.round(minutes / 60)} ชั่วโมง` : `${Math.round(minutes / (24 * 60))} วัน`;
