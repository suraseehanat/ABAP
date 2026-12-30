import type { PageProps } from '../../pages.ts';
import { Empty, Page, Waiting } from '../../ui.tsx';
import { useList, useWork } from './kept.ts';
import { OUTSIDE } from './lines.ts';
import { RoomPicker } from './RoomPicker.tsx';
import { ScanRoom } from './ScanRoom.tsx';

/** One area: choose the room once at the door, then scan everything in it. Works from the phone alone. */
export function AreaPage({ user, params: { no, location }, query }: PageProps) {
  const onPhone = useList(user, no);
  const work = useWork(user, no, location);
  if (!work) return <Page><Waiting error={onPhone.error} again={onPhone.load} /></Page>;
  const area = work.list.areas.find(a => a.location === location && a.mine);
  if (!area) return <NotMine />;
  const room = query.get('room');
  return room !== null && [...area.rooms, OUTSIDE].includes(room)
    ? <ScanRoom key={room} user={user} work={{ ...work, room }} refresh={onPhone.refresh} />
    : <RoomPicker user={user} work={work} onPhone={onPhone} />;
}
const NotMine = () => (
  <Page><Empty title="พื้นที่นี้ไม่ได้อยู่ในรายชื่อของคุณ" hint="กลับไปเลือกพื้นที่ของคุณในหน้าตรวจนับ" /></Page>
);
