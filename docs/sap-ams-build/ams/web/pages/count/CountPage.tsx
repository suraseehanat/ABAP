import { Button, List, ListItemStandard, Title } from '@ui5/webcomponents-react';
import { useEffect } from 'react';
import { say } from '../../../shared/messages.ts';
import { COUNT_FILE, type HeldItem, type MyRound, type User } from '../../../shared/types.ts';
import { askToStay, iphoneNotInstalled } from '../../offline/app.ts';
import { clearOld, clockWrong, keptList, loadList, myCount } from '../../offline/list.ts';
import { send } from '../../offline/send.ts';
import { dropRefused, keepPhoto } from '../../offline/store.ts';
import type { PageProps } from '../../pages.ts';
import { go } from '../../router.ts';
import { Empty, Page, Strip, time, useAction, useLoad, Waiting } from '../../ui.tsx';
import { useKept, useQueue } from './kept.ts';
import { joined, PhotoButton, QueueStrip } from './parts.tsx';

/** Where a counter starts: load the list while there is a network, then choose the area. */
export function CountPage({ user }: PageProps) {
  const { data, error, again } = useLoad(() => myCount(user.userId), [user.userId]);
  useEffect(() => { if (data?.fresh) clearOld(data); }, [data]);
  const nothing = <Empty title="ยังไม่มีข้อมูลในโทรศัพท์" hint="เปิดหน้านี้อีกครั้งเมื่อมีสัญญาณ" />;
  if (!data) return error ? <Page error={error}>{nothing}</Page> : <Waiting />;
  return (
    <Page error={error}>
      {!data.fresh && <Strip design="Critical">ไม่มีสัญญาณ ใช้รายการที่อยู่ในโทรศัพท์</Strip>}
      <QueueStrip user={user} />
      <Refused user={user} />
      {data.held.map(h => <Held key={h.lineId} item={h} user={user} again={again} />)}
      {data.rounds.map(r => <Round key={r.roundNo} round={r} />)}
      {!data.rounds.length && !data.held.length &&
        <Empty title="ยังไม่มีพื้นที่ให้คุณนับ" hint="พื้นที่จะขึ้นที่นี่เมื่อบัญชีสินทรัพย์กดเริ่มรอบที่มีชื่อคุณ" />}
    </Page>
  );
}

function Round({ round }: { round: MyRound }) {
  const list = useKept(async () => await keptList(round.roundNo) ?? null, [round.roundNo]);
  const { busy, error, run } = useAction();
  const load = () => run(async () => { await loadList(round.roundNo); await askToStay(); });
  useEffect(() => { if (list === null) load(); }, [list === null]);      // nobody should have to remember this at the door
  const wrong = list ? clockWrong(list) : 0;
  const state = list ? `รายการในโทรศัพท์ ${list.items.length} ชิ้น โหลดเมื่อ ${time(list.serverTime)}`
    : busy ? 'กำลังโหลดรายการลงโทรศัพท์' : 'ยังไม่มีรายการในโทรศัพท์';
  const open = (area: HTMLElement) => go(`/count/${round.roundNo}/${area.dataset.location}`);
  return (
    <section className="card count-round">
      <Title level="H4">{round.roundNo} {round.plantName}</Title>
      <p>{round.status === 'ตามของ' ? 'ขั้นตามของ นับซ้ำได้จนกว่าจะปิดรอบ' : 'กำลังนับ'}</p>
      {error && <Strip design="Negative">{error}</Strip>}
      <div className="count-loaded">
        <p>{state}</p>
        <Button design="Transparent" disabled={busy} onClick={load}>{list ? 'โหลดใหม่' : 'โหลดรายการ'}</Button>
      </div>
      {wrong > 0 && <Strip design="Critical">
        นาฬิกาโทรศัพท์ต่างจากระบบ {howLong(wrong)} ตั้งเวลาเป็นแบบอัตโนมัติแล้วกดโหลดใหม่ก่อนเริ่มนับ
      </Strip>}
      {list && iphoneNotInstalled() && <Strip>
        ก่อนเริ่มนับ กดแชร์ แล้วเลือกเพิ่มไปยังหน้าจอโฮม และเปิดจากไอคอนนั้น
        ใน Safari รายการที่ค้างจะหายเมื่อไม่ได้เปิดหน้านี้ 7 วัน
      </Strip>}
      <List className="count-places" onItemClick={e => open(e.detail.item as HTMLElement)}>
        {round.areas.map(a => (
          <ListItemStandard key={a.location} data-location={a.location} type="Navigation" text={a.location} description={a.name}
            additionalText={a.finishedAt ? 'จบแล้ว' : undefined} additionalTextState="Positive" />
        ))}
      </List>
    </section>
  );
}

/** What the server did not take is not counted, so the counter has to read why before it disappears. */
function Refused({ user }: { user: User }) {
  const queue = useQueue(user);
  if (!queue) return null;
  const { others, refused } = queue;
  return <>
    {others > 0 && <Strip design="Critical">
      ในโทรศัพท์นี้มี {others} รายการของคนอื่นที่ยังไม่ได้ส่ง ให้เจ้าของล็อกอินในเครื่องนี้ แล้วระบบจะส่งให้
    </Strip>}
    {refused.length > 0 && <section className="card count-round">
      <Title level="H5">ระบบไม่รับ {refused.length} รายการ</Title>
      {refused.map(r => <p key={r.id}><b>{r.name}</b><br />{say(r.why)}</p>)}
      <Button onClick={() => dropRefused(refused.map(r => r.id))}>อ่านแล้ว ลบออกจากโทรศัพท์</Button>
    </section>}
  </>;
}

/** Nobody saw an item this user holds. A photo of its label settles it, a phone call does not. */
function Held({ item, user, again }: { item: HeldItem; user: User; again: () => void }) {
  async function take(photo: Blob) {
    await keepPhoto({ lineId: item.lineId, userId: user.userId }, photo, COUNT_FILE.holder);
    await send(user).then(again, () => { });          // without a network it goes later by itself
  }
  return (
    <section className="card count-round">
      <Title level="H4">ของที่คุณถือ ไม่มีใครเห็นตอนนับ</Title>
      <b>{item.name}</b>
      <p>{joined([item.tagNo, item.serialNo && `serial ${item.serialNo}`])}</p>
      {item.photos ? <p>ส่งแล้ว {item.photos} รูป รอผู้ดูแลพื้นที่ตรวจ</p>
        : <p>ถ่ายให้เห็นเลขป้ายกับ serial number ในรูปเดียวกัน</p>}
      <PhotoButton main={!item.photos} onPhoto={take}>{item.photos ? 'ถ่ายเพิ่ม' : 'ถ่ายรูปส่ง'}</PhotoButton>
    </section>
  );
}
const howLong = (minutes: number) => minutes < 120 ? `${minutes} นาที`
  : minutes < 48 * 60 ? `${Math.round(minutes / 60)} ชั่วโมง` : `${Math.round(minutes / (24 * 60))} วัน`;
