import { Button, Dialog, List, ListItemStandard, Title } from '@ui5/webcomponents-react';
import { useState } from 'react';
import type { FinishAnswer, User } from '../../../shared/types.ts';
import { finish } from '../../offline/send.ts';
import { Back, Page, Strip, useAction } from '../../ui.tsx';
import { moveTo, useOnline, type Work } from './kept.ts';
import { itemsOf, missing, OUTSIDE, roomName } from './lines.ts';
import { QueueStrip } from './parts.tsx';

/** The rooms of the area, each with how many items are still missing. The names come after the first walk through a room. */
export function RoomPicker({ user, work, refresh }: { user: User; work: Work; refresh: () => Promise<unknown> }) {
  const { list, area } = work;
  const place = list.areas.find(a => a.location === area.location)!;
  const [asking, setAsking] = useState(false);
  const [answer, setAnswer] = useState<FinishAnswer>();
  const { busy, error, run } = useAction();
  const counting = list.status === 'กำลังนับ';

  async function end() {
    await run(async () => { setAnswer(await finish(user, list.roundNo, area.location)); refresh(); });
    setAsking(false);
  }
  const enter = (item: HTMLElement) => moveTo(user, area, { room: item.dataset.room! });
  const rooms = [...place.rooms, OUTSIDE];
  const mayEnd = counting && !place.finishedAt;
  return (
    <Page error={error} footer={<>
      <Back to="/count" />
      {mayEnd && <Button design="Emphasized" disabled={busy} onClick={() => setAsking(true)}>จบพื้นที่ {area.location}</Button>}
    </>}>
      <Title level="H4">{counting ? 'กำลังจะนับห้องไหน' : 'นับซ้ำห้องไหน'}</Title>
      <p>พื้นที่ {area.location} {place.name} · {list.roundNo}</p>
      <QueueStrip user={user} />
      {answer && <Ended location={area.location} answer={answer} />}
      {!answer && counting && !mayEnd && <Strip>พื้นที่นี้จบแล้ว ถ้ายังมีห้องที่ไม่ได้เข้า เลือกห้องแล้วสแกนต่อได้</Strip>}
      <List className="count-places" onItemClick={e => enter(e.detail.item as HTMLElement)}>
        {rooms.map(room => (
          <ListItemStandard key={room} data-room={room} type="Navigation" text={roomName(room)}
            description={room ? undefined : 'ลานจอด ทางเดิน'} {...stateOf(work, room)} />
        ))}
      </List>
      <EndDialog open={asking} work={work} rooms={rooms} busy={busy} onClose={() => setAsking(false)} onEnd={end} />
    </Page>
  );
}
function stateOf(work: Work, room: string) {
  const left = missing(work, room).length;
  if (!itemsOf(work, room).length) return { additionalText: 'ไม่มีของในรายการ' };
  return left ? { additionalText: `ขาดอีก ${left} ชิ้น`, additionalTextState: 'Critical' as const }
    : { additionalText: 'ครบแล้ว', additionalTextState: 'Positive' as const };
}

/** The last look before the counter gives the area out of his hands. */
function EndDialog({ open, work, rooms, busy, onClose, onEnd }: {
  open: boolean; work: Work; rooms: string[]; busy: boolean; onClose: () => void; onEnd: () => void;
}) {
  const online = useOnline();
  const left = missing(work).length;
  const notWalked = rooms.filter(r => !work.area.walked.includes(r) && missing(work, r).length);
  return (
    <Dialog open={open} headerText={`จบพื้นที่ ${work.area.location}`} onClose={onClose} footer={
      <div className="count-buttons">
        <Button onClick={onClose}>นับต่อ</Button>
        <Button design="Emphasized" disabled={busy || !online} onClick={onEnd}>{busy ? 'กำลังส่ง' : 'จบพื้นที่'}</Button>
      </div>}>
      <div className="count-ask">
        {notWalked.length > 0 && <Strip design="Critical">ยังไม่ได้กดสแกนครบห้อง {notWalked.map(roomName).join(', ')}</Strip>}
        <p>{left ? `ยังไม่เห็น ${left} ชิ้น ถ้าไม่มีใครเจอในพื้นที่อื่น ชิ้นเหล่านี้จะเป็น หาไม่เจอ` : 'เห็นครบทุกชิ้นแล้ว'}</p>
        <p>หลังจบพื้นที่ คนที่นับไปแล้วแก้ผลของตัวเองไม่ได้ ต้องให้คนอื่นนับซ้ำ</p>
        {!online && <Strip design="Negative">ไม่มีสัญญาณ จบพื้นที่ได้เมื่อส่งข้อมูลครบแล้ว</Strip>}
      </div>
    </Dialog>
  );
}
function Ended({ location, answer }: { location: string; answer: FinishAnswer }) {
  if (answer.finished) return <Strip design="Positive">จบพื้นที่ {location} แล้ว ข้อมูลส่งครบ</Strip>;
  const who = answer.waitingFor.map(p => p.waiting ? `${p.name} ส่งอีก ${p.waiting} รายการ` : p.name).join(', ');
  return <Strip design="Critical">ส่วนของคุณจบแล้ว รอ {who} พื้นที่จะจบเมื่อเขากดจบพื้นที่เหมือนกัน</Strip>;
}
