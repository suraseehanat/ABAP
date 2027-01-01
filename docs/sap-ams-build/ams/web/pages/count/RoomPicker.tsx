import { Button, Dialog, List, ListItemStandard, Title } from '@ui5/webcomponents-react';
import { useState } from 'react';
import type { FinishAnswer, User } from '../../../shared/types.ts';
import { finish } from '../../offline/send.ts';
import { Back, Page, Strip, useAction } from '../../ui.tsx';
import { atWork, openRoom, useOnline, useQueue, type ListOnPhone, type Work } from './kept.ts';
import { itemsOf, missing, OUTSIDE, roomLabel } from './lines.ts';
import { Loaded } from './Loaded.tsx';
import { OthersStrip, QueueStrip } from './parts.tsx';

/** The rooms of the area, each with how many items are still missing. The names come after the first walk through a room. */
export function RoomPicker({ user, work, onPhone }: { user: User; work: Work; onPhone: ListOnPhone }) {
  const { list, area } = work;
  const place = list.areas.find(a => a.location === area.location)!;
  const [asking, setAsking] = useState(false);
  const [answer, setAnswer] = useState<FinishAnswer>();
  const { busy, error, run } = useAction();
  const counting = list.status === 'กำลังนับ';

  async function end() {
    await run(async () => { setAnswer(await finish(user, list.roundNo, area.location)); onPhone.refresh(); });
    setAsking(false);
  }
  const enter = (room: string) => atWork(user, area).then(() => openRoom(work, room));
  const rooms = [...place.rooms, OUTSIDE];
  const mayEnd = counting && !place.finishedAt;
  return (
    <Page error={error} footer={<>
      <Back to="/count" />
      {mayEnd && <Button design="Emphasized" disabled={busy} onClick={() => setAsking(true)}>จบพื้นที่ {area.location}</Button>}
    </>}>
      <Title>{counting ? 'เลือกห้องที่จะนับ' : 'เลือกห้องที่จะนับซ้ำ'}</Title>
      <p>พื้นที่ {area.location} {place.name} · {list.roundNo}</p>
      {!answer && <Loaded {...onPhone} />}
      <OthersStrip user={user} />
      <QueueStrip user={user} />
      {answer && <Ended user={user} location={area.location} answer={answer} />}
      {!answer && counting && !mayEnd && <Strip>พื้นที่นี้จบแล้ว ถ้ายังมีห้องที่ไม่ได้เข้า เลือกห้องแล้วสแกนต่อได้</Strip>}
      <List className="count-places" onItemClick={e => enter((e.detail.item as HTMLElement).dataset.room!)}>
        {rooms.map(room => (
          <ListItemStandard key={room} data-room={room} type="Navigation" text={roomLabel(room)}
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
      <div className="ask-buttons">
        <Button onClick={onClose}>นับต่อ</Button>
        <Button design="Emphasized" disabled={busy || !online} onClick={onEnd}>{busy ? 'กำลังส่ง' : 'จบพื้นที่'}</Button>
      </div>}>
      <div className="count-ask">
        {notWalked.length > 0 && <Strip design="Critical">ยังไม่ได้กดสแกนครบห้อง {notWalked.map(roomLabel).join(', ')}</Strip>}
        <p>{left ? `ยังไม่เห็น ${left} ชิ้น ถ้าไม่มีใครเจอในพื้นที่อื่น ชิ้นเหล่านี้จะเป็น หาไม่เจอ` : 'เห็นครบทุกชิ้นแล้ว'}</p>
        <p>หลังจบพื้นที่ คนที่นับไปแล้วแก้ผลของตัวเองไม่ได้ ต้องให้คนอื่นนับซ้ำ</p>
        {!online && <Strip design="Negative">ไม่มีสัญญาณ จบพื้นที่ได้เมื่อส่งข้อมูลครบแล้ว</Strip>}
      </div>
    </Dialog>
  );
}
function Ended({ user, location, answer }: { user: User; location: string; answer: FinishAnswer }) {
  const photos = useQueue(user)?.photos;
  if (answer.finished) return <>
    <Strip design="Positive">
      จบพื้นที่ {location} แล้ว {photos ? `ผลนับส่งครบ เหลือ ${photos} รูป เปิด AMS ไว้จนส่งหมด` : 'ข้อมูลส่งครบ'}
    </Strip>
    {answer.unheard.length > 0 && <Strip design="Critical">
      ระบบยังไม่เคยได้รับข้อมูลพื้นที่นี้จาก {answer.unheard.join(', ')} ถ้าเขานับที่นี่ด้วย ให้เปิด AMS จนส่งครบ
    </Strip>}
  </>;
  const who = answer.waitingFor.map(p => p.waiting ? `${p.name} ส่งอีก ${p.waiting} รายการ` : p.name).join(', ');
  // whoever has pressed already only has to send the rest, and the server ends the area then
  const next = answer.waitingFor.every(p => p.pressed) ? 'พื้นที่จะจบเองเมื่อส่งครบ'
    : 'พื้นที่จะจบเมื่อเขากดจบพื้นที่เหมือนกัน';
  return <Strip design="Critical">ส่วนของคุณจบแล้ว รอ {who} {next}</Strip>;
}
