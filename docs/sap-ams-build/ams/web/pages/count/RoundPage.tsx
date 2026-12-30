import { Button, ObjectStatus, Tab, TabContainer, Title } from '@ui5/webcomponents-react';
import { useState } from 'react';
import { flushSync } from 'react-dom';
import { say } from '../../../shared/messages.ts';
import type { CountThing, RoundView } from '../../../shared/types.ts';
import { api, ApiError } from '../../api.ts';
import { Ask } from '../../Ask.tsx';
import type { PageProps } from '../../pages.ts';
import { go } from '../../router.ts';
import { Back, Page, Strip, time, tone, useAction, useLoad, Waiting } from '../../ui.tsx';
import { joined } from './parts.tsx';
import { RoundForm } from './RoundForm.tsx';
import { RoundItems } from './RoundItems.tsx';
import { RoundReport } from './RoundReport.tsx';
import { RoundSap } from './RoundSap.tsx';
import { RoundSummary } from './RoundSummary.tsx';

const TABS = ['สรุป', 'รายชิ้น', 'ส่งไป SAP'];

/** One round on one page: what was found, who follows it, what goes to SAP, and the next step for the user who looks. */
export function RoundPage({ user, params: { no } }: PageProps) {
  const { data: round, error, busy, again } = useLoad(() => api.get<RoundView>(`/rounds/${no}`), [no]);
  const things = useLoad(() => api.get<CountThing[]>(`/rounds/${no}/lines`), [no]);
  const [tab, setTab] = useState(0);
  const [form, setForm] = useState(false);
  const [report, setReport] = useState(false);
  const [asking, setAsking] = useState<'close' | 'delete'>();
  const [outside, setOutside] = useState<string[]>([]);     // things that stand in none of the areas
  const step = useAction();
  if (!round) return <Page footer={<Back to="/rounds" />}><Waiting error={error} again={again} /></Page>;

  const accounting = user.roles.some(r => r.role === 'บัญชีสินทรัพย์');
  const refresh = async () => { await Promise.all([again(), things.again()]); };
  const press = (name: 'start' | 'close') => step.run(async () => {
    setOutside([]);
    await api.post(`/rounds/${no}/${name}`).catch((e: ApiError) => {
      if (e.code === 'items_without_area') setOutside(e.detail);
      throw e;
    });
    await refresh();
  });
  const { phones } = round.missing;                   // they could still send something, but not after the round is closed
  const closeAsk = () => setAsking(undefined);
  function saved() {
    setForm(false);
    step.clear(); setOutside([]);                     // what stopped the start may be put right now
    refresh();
  }
  function printReport() {
    flushSync(() => setReport(true));                 // the paper has to stand in the page before the printer looks
    print();
  }
  const following = round.status === 'ตามของ';
  const left = whatIsLeft(round);
  const mayClose = accounting && following && !left;
  const views = [
    <RoundSummary round={round} user={user} step={step} onChange={refresh} />,
    <RoundItems round={round} user={user} things={things} onChange={refresh} />,
    <RoundSap round={round} />,
  ];
  return <>
    <Page wide error={step.error || error} busy={busy} footer={<>
      {round.lockedAt && <Button disabled={!things.data} onClick={printReport}>พิมพ์ผล</Button>}
      {accounting && round.status === 'เตรียม' && <>
        <Button design="Transparent" onClick={() => setAsking('delete')}>ลบรอบ</Button>
        <Button onClick={() => setForm(true)}>แก้พื้นที่และคนนับ</Button>
        <Button design="Emphasized" disabled={step.busy} onClick={() => press('start')}>เริ่มนับ</Button>
      </>}
      {mayClose && <Button design="Emphasized" disabled={step.busy}
        onClick={() => phones.length ? setAsking('close') : press('close')}>ปิดรอบ</Button>}
    </>}>
      <header className="count-round-head">
        <Title>ตรวจนับ {round.roundNo}</Title>
        <ObjectStatus state={tone(round.status)}>{round.status}</ObjectStatus>
        <p>{joined(factsOf(round))}</p>
      </header>
      {outside.length > 0 && <Strip design="Critical">
        อยู่นอกพื้นที่ที่เลือก {outside.length} ชิ้น ได้แก่ {joined(counted(outside), ', ')}
      </Strip>}
      {round.status === 'เตรียม' && round.openRequests > 0 && <Strip design="Critical">
        ยังมีคำขอค้าง {round.openRequests} ใบ ปิดให้หมดก่อนเริ่มนับ ไม่เช่นนั้นของที่ย้ายแล้วจะขึ้นเป็น ผิดที่
      </Strip>}
      {following && left && <Strip>ยังปิดรอบไม่ได้ {left}</Strip>}
      <TabContainer onTabSelect={e => setTab(e.detail.tabIndex)}>
        {TABS.map((name, n) => <Tab key={name} text={name} selected={n === tab}>{n === tab && views[n]}</Tab>)}
      </TabContainer>
      {form && <RoundForm round={round} onClose={() => setForm(false)} onSaved={saved} />}
      {asking === 'delete' && <Ask title={`ลบรอบ ${no}`} ok="ลบรอบ" onClose={closeAsk}
        onOk={async () => { await api.post(`/rounds/${no}/delete`); go('/rounds', true); }}>
        <p>
          รอบนี้ยังไม่เริ่มนับ จึงลบได้ พื้นที่กับชื่อคนนับที่เลือกไว้จะหายไป
          แล้วเปิดรอบใหม่ของโรงงานนี้ได้
        </p>
      </Ask>}
      {asking === 'close' && <Ask title={`ปิดรอบ ${no}`} ok="ปิดรอบโดยไม่รอ" onClose={closeAsk}
        onOk={async () => {
          await api.post(`/rounds/${no}/close`, { withoutPhones: true });
          closeAsk();
          await refresh();
        }}>
        <p>{say('round_phones')}</p>
        {phones.map(p => <p key={p.location + p.name}>
          {p.name} พื้นที่ {p.location} ค้าง {p.waiting} รายการ ติดต่อล่าสุด {time(p.heardAt)}
        </p>)}
      </Ask>}
    </Page>
    {report && things.data && <RoundReport round={round} things={things.data} />}
  </>;
}

/** Fifty chairs with one name are one entry: "เก้าอี้สำนักงาน (OFFICE) 50 ชิ้น". */
const counted = (names: string[]) => [...new Set(names)].map(name => {
  const times = names.filter(n => n === name).length;
  return times > 1 ? `${name} ${times} ชิ้น` : name;
});
/** The three conditions for closing, in the words of the page. Empty when nothing is left. */
const whatIsLeft = ({ missing: m }: RoundView) => joined([
  m.noResult && `มี ${m.noResult} ชิ้นที่ยังไม่มีผล`,
  m.open && `เหลือ ${m.open} ชิ้นที่ยังไม่มีข้อสรุป`,
  m.unsigned.length && `หัวหน้าแผนกยังไม่เซ็น ${m.unsigned.join(', ')}`,
], ' และ ');
const factsOf = (r: RoundView) => [
  `โรงงาน ${r.plant} ${r.plantName}`,
  r.lockedAt && `ต้องนับ ${r.expected} ชิ้น`,
  r.lockedAt && `จบแล้ว ${r.areas.filter(a => a.finishedAt).length} จาก ${r.areas.length} พื้นที่`,
  r.lockedAt ? `ล็อกรายการเมื่อ ${time(r.lockedAt)}` : `เปิดรอบเมื่อ ${time(r.openedAt)}`,
  r.closedAt && `ปิดรอบเมื่อ ${time(r.closedAt)}`,
];
