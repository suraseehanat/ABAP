import { Button, List, ListItemStandard, Title } from '@ui5/webcomponents-react';
import { useEffect } from 'react';
import { say } from '../../../shared/messages.ts';
import { COUNT_FILE, type HeldItem, type MyRound, type User } from '../../../shared/types.ts';
import { clearOld, myCount } from '../../offline/list.ts';
import { send } from '../../offline/send.ts';
import { dropRefused, keepPhoto, sendAgain } from '../../offline/store.ts';
import type { PageProps } from '../../pages.ts';
import { PhotoButton } from '../../PhotoButton.tsx';
import { go } from '../../router.ts';
import { Empty, Page, Strip, useLoad, Waiting } from '../../ui.tsx';
import { useList, useQueue } from './kept.ts';
import { Loaded } from './Loaded.tsx';
import { joined, OthersStrip, QueueStrip } from './parts.tsx';

/** Where a counter starts: load the list while there is a network, then choose the area. */
export function CountPage({ user }: PageProps) {
  const { data, error, again } = useLoad(() => myCount(user), [user.userId]);
  useEffect(() => { if (data?.fresh) clearOld(user, data); }, [data]);
  if (!data) return <Page><Waiting error={error} again={again} /></Page>;
  return (
    <Page error={error}>
      {!data.fresh && <Strip design="Critical">ต่อระบบไม่ได้ ใช้รายการที่อยู่ในโทรศัพท์</Strip>}
      <QueueStrip user={user} />
      <OthersStrip user={user} />
      <Refused user={user} />
      {data.held.map(h => <Held key={h.lineId} item={h} user={user} again={again} />)}
      {data.rounds.map(r => <Round key={r.roundNo} round={r} user={user} />)}
      {!data.rounds.length && !data.held.length &&
        <Empty title="ยังไม่มีพื้นที่ให้คุณนับ" hint="พื้นที่จะขึ้นที่นี่เมื่อบัญชีสินทรัพย์กดเริ่มรอบที่มีชื่อคุณ" />}
    </Page>
  );
}

function Round({ round, user }: { round: MyRound; user: User }) {
  const onPhone = useList(user, round.roundNo);       // loads at once: nobody should have to remember this at the door
  const open = (area: HTMLElement) => go(`/count/${round.roundNo}/${area.dataset.location}`);
  return (
    <section className="card count-round">
      <Title>{round.roundNo} {round.plantName}</Title>
      <p>{round.status === 'ตามของ' ? 'ขั้นตามของ นับซ้ำได้จนกว่าจะปิดรอบ' : 'กำลังนับ'}</p>
      <Loaded {...onPhone} />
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
  const refused = useQueue(user)?.refused;
  if (!refused?.length) return null;
  const ids = refused.map(r => r.id);
  return (
    <section className="card count-round">
      <Title>ระบบไม่รับ {refused.length} รายการ</Title>
      {refused.map(r => <p key={r.id}><b>{r.name}</b><br />{say(r.why)}</p>)}
      <div className="ask-buttons">
        <Button onClick={() => sendAgain(ids).then(() => send(user)).catch(() => { })}>ส่งใหม่</Button>
        <Button onClick={() => dropRefused(ids)}>อ่านแล้ว ลบออกจากโทรศัพท์</Button>
      </div>
    </section>
  );
}

/** Nobody saw an item this user holds. A photo of its label settles it, a phone call does not. */
function Held({ item, user, again }: { item: HeldItem; user: User; again: () => void }) {
  async function take(photo: Blob) {
    await keepPhoto({ lineId: item.lineId, userId: user.userId }, photo, COUNT_FILE.holder);
    await send(user).then(again, () => { });          // without a network it goes later by itself
  }
  return (
    <section className="card count-round">
      <Title wrappingType="Normal">ตอนตรวจนับ ไม่มีใครเจอของที่คุณถืออยู่</Title>
      <b>{item.name}</b>
      <p>{joined([item.tagNo, item.serialNo && `serial ${item.serialNo}`])}</p>
      {item.photos ? <p>ส่งแล้ว {item.photos} รูป รอผู้ดูแลพื้นที่ตรวจ</p>
        : <p>ถ่ายให้เห็นเลขป้ายกับ serial number ในรูปเดียวกัน</p>}
      <PhotoButton main={!item.photos} onPhoto={take}>{item.photos ? 'ถ่ายเพิ่ม' : 'ถ่ายรูปส่ง'}</PhotoButton>
    </section>
  );
}
