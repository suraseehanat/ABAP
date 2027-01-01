import { Button, Title } from '@ui5/webcomponents-react';
import { useState } from 'react';
import { MESSAGES, say } from '../../../shared/messages.ts';
import type { CountListItem, User } from '../../../shared/types.ts';
import { messageOf } from '../../api.ts';
import { keptList } from '../../offline/list.ts';
import { send } from '../../offline/send.ts';
import { keepLine, type KeptLine } from '../../offline/store.ts';
import { Scanner, signal } from '../../Scanner.tsx';
import { Page, Strip } from '../../ui.tsx';
import { atWork, openRoom, type Work } from './kept.ts';
import { LastScan } from './LastScan.tsx';
import { itemsOf, missing, readLabel, roomLabel } from './lines.ts';
import { NoLabel } from './NoLabel.tsx';
import { joined, QueueStrip } from './parts.tsx';

/** When the camera does not help, the way out here is the button ไม่มีป้าย, not a field for the number. */
const words = (code: string) => MESSAGES[`count_${code}`] ?? say(code);

/** The camera stays on, and every label gives its result at once. Only the last one is shown, large. */
export function ScanRoom({ user, work, refresh }: { user: User; work: Work; refresh: () => Promise<unknown> }) {
  const { area, lines } = work, room = work.room!;
  const [last, setLast] = useState<{ id: string; again: boolean }>();
  const [problem, setProblem] = useState('');
  const [byHand, setByHand] = useState<{ insteadOf?: KeptLine }>();    // the dialog for what no scan can tell
  const left = missing(work, room);
  const shown = lines.find(l => l.lineId === last?.id);
  const namesOpen = area.walked.includes(room) && left.length > 0;

  function show(line: KeptLine, again: boolean) {
    setProblem('');
    setLast({ id: line.lineId, again });
    signal(again || line.result === 'ตรง');
  }
  /** Stored first, shown second, sent when there is a network. */
  async function count(line: KeptLine, photo?: Blob) {
    await keepLine(line, photo);
    show(line, false);
    send(user).catch(() => { });
  }
  function fail(e: unknown) {
    signal(false);
    setLast(undefined);
    setProblem(messageOf(e));
  }
  async function read(text: string) {
    try {
      const { line, again } = readLabel(user, work, text);
      if (again) show(line, true); else await count(line);
    } catch (e) { fail(e); }
  }
  const leave = () => openRoom(work);
  /** The partner may have scanned the rest, so the server is asked first, but nobody waits long for a weak signal. */
  async function roomDone() {
    setLast(undefined);                               // makes room for the names of what is missing
    await Promise.race([refresh(), new Promise(ok => setTimeout(ok, 1500))]);
    const list = await keptList(user, work.list.roundNo) ?? work.list;
    await atWork(user, area, [...new Set([...area.walked, room])]);
    if (!missing({ ...work, list }, room).length) leave();
  }
  return (
    <Page footer={<>
      <Button onClick={() => setByHand({})}>ไม่มีป้าย</Button>
      {namesOpen ? <Button design="Emphasized" onClick={leave}>ไปห้องอื่น</Button>
        : <Button design="Emphasized" onClick={roomDone}>สแกนครบห้องแล้ว</Button>}
    </>}>
      <div className="counting">
        <div className="count-room">
          <Title>{area.location} / {roomLabel(room)}</Title>
          <b>{left.length ? `ขาดอีก ${left.length} ชิ้น` : itemsOf(work, room).length ? 'ครบแล้ว' : 'ไม่มีของในรายการ'}</b>
          <Button design="Transparent" onClick={leave}>เปลี่ยนห้อง</Button>
        </div>
        <QueueStrip user={user} short />
        <Scanner onRead={read} paused={!!byHand} words={words} />
        {problem && <Strip design="Negative">{problem}</Strip>}
        {shown && <LastScan key={shown.itemId ?? shown.tagNo ?? shown.lineId} user={user} work={work} line={shown}
          again={last!.again} onLine={line => count(line).catch(fail)} onWrong={() => setByHand({ insteadOf: shown })} />}
        {namesOpen && <NotSeen items={left} />}
      </div>
      <NoLabel open={!!byHand} insteadOf={byHand?.insteadOf} user={user} work={work}
        onLine={count} onClose={() => setByHand(undefined)} />
    </Page>
  );
}

/** The names, after the first walk: before that a counter would only tick off what he expects to see. */
const NotSeen = ({ items }: { items: CountListItem[] }) => (
  <section className="card count-round">
    <Title>ยังไม่เห็น {items.length} ชิ้น มองรอบห้องอีกครั้ง</Title>
    {items.map(i => <p key={i.itemId}><b>{i.name}</b><br />{joined(factsOf(i))}</p>)}
  </section>
);
const factsOf = (i: CountListItem) => [
  i.tagNo, i.serialNo && `serial ${i.serialNo}`, i.holderNo && `ผู้ถือครอง ${i.holderNo}`,
  i.itemStatus !== 'พร้อมใช้' && i.itemStatus,
];
