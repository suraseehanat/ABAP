import type { PageProps } from '../../pages.ts';
import { Empty, Page, Waiting } from '../../ui.tsx';
import { useWork } from './kept.ts';
import { RoomPicker } from './RoomPicker.tsx';
import { ScanRoom } from './ScanRoom.tsx';

/** One area: choose the room once at the door, then scan everything in it. Works from the phone alone. */
export function AreaPage({ user, params: { no, location } }: PageProps) {
  const { work, error, refresh } = useWork(user, no, location);
  if (!work) return error ? <NoList error={error} /> : <Waiting />;
  if (!work.list.areas.some(a => a.location === location && a.mine)) return <NotMine />;
  return work.area.room === undefined
    ? <RoomPicker user={user} work={work} refresh={refresh} />
    : <ScanRoom key={work.area.room} user={user} work={work} refresh={refresh} />;
}
const NoList = ({ error }: { error: string }) => (
  <Page error={error}>
    <Empty title="ยังไม่มีรายการในโทรศัพท์" hint="ไปที่ที่มีสัญญาณแล้วเปิดหน้านี้อีกครั้ง หลังจากนั้นนับต่อได้แม้ไม่มีสัญญาณ" />
  </Page>
);
const NotMine = () => (
  <Page><Empty title="พื้นที่นี้ไม่ได้อยู่ในรายชื่อของคุณ" hint="กลับไปเลือกพื้นที่ของคุณในหน้าตรวจนับ" /></Page>
);
