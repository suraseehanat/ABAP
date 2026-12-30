// Did AMS read SAP this morning, and if not, who has to do what. Everybody else sees only the old time of reading.
import { Button, CheckBox, Dialog, Title } from '@ui5/webcomponents-react';
import { useState } from 'react';
import type { Overdue, SyncPage as Data } from '../../../shared/types.ts';
import { api } from '../../api.ts';
import type { PageProps } from '../../pages.ts';
import { go } from '../../router.ts';
import { Empty, Page, Strip, time, useAction, useLoad, Waiting } from '../../ui.tsx';
import { usePoll } from './poll.ts';
import { RunTable } from './RunTable.tsx';
import './sync.css';
import { failure } from './words.ts';

export function SyncPage({ user }: PageProps) {
  const [single, setSingle] = useState(false);
  const [asking, setAsking] = useState(false);
  const { data, error, again } = useLoad(() => api.get<Data>(`/sync?single=${single ? 1 : 0}`), [single]);
  const action = useAction();
  const running = data?.runs.some(r => r.running);
  usePoll(running, again);
  if (!data) return <Page error={error}>{error ? <Button onClick={again}>ลองใหม่</Button> : <Waiting />}</Page>;

  const newest = data.runs.find(r => r.mode === 'master');
  const gone = newest?.error?.startsWith('sync_gone') ? failure(newest.error).detail : '';
  const admin = user.roles.some(r => r.role === 'ผู้ดูแลระบบ AMS');
  const read = (missingIsTrue: boolean) => action.run(async () => {
    setAsking(false);
    await api.post('/sync', { missingIsTrue });
    setSingle(false);
    await again();
  });
  return (
    <Page wide error={action.error || error} footer={admin && <>
      {gone && <Button disabled={running} onClick={() => setAsking(true)}>ทะเบียนถูกลบจริง</Button>}
      <Button design="Emphasized" disabled={running || action.busy} onClick={() => read(false)}>
        {running ? 'กำลังอ่าน' : 'อ่านใหม่ทั้งบริษัท'}
      </Button>
    </>}>
      <Freshness data={data} />
      {data.overdue.length > 0 && <OverdueList rows={data.overdue} mine={user.roles.map(r => r.role)} />}
      <section className="card sync-block">
        <div className="sync-bar">
          <Title level="H5">รอบอ่าน</Title>
          <CheckBox text="ดูรอบที่อ่านทีละใบ" checked={single} onChange={e => setSingle(e.target.checked)} />
        </div>
        {data.runs.length ? <RunTable runs={data.runs} />
          : <Empty title={single ? 'ยังไม่มีใครกดอ่านใหม่ทีละใบ' : 'ยังไม่เคยอ่าน'}
            hint={single ? 'กดได้ที่หน้าเครื่อง' : 'รอบแรกเริ่มเองเวลา 05:00 หรือให้ผู้ดูแลระบบ AMS กดอ่าน'} />}
      </section>
      {asking && <Dialog open headerText="ทะเบียนถูกลบจาก SAP จริงหรือไม่" onClose={() => setAsking(false)} footer={
        <div className="sync-buttons">
          <Button onClick={() => setAsking(false)}>ยังไม่แน่ใจ</Button>
          <Button design="Emphasized" onClick={() => read(true)}>ลบจริง อ่านต่อ</Button>
        </div>}>
        <p className="sync-text">{gone}</p>
        <p className="sync-text">
          กดอ่านต่อเมื่อทีม SAP ยืนยันแล้วว่าทะเบียนเหล่านี้ถูกลบหรือย้ายไปเก็บถาวร AMS จะจดว่าหาไม่เจอ และเก็บสำเนาเดิมไว้
        </p>
      </Dialog>}
    </Page>
  );
}

function Freshness({ data }: { data: Data }) {
  if (!data.lastGood)
    return <Strip design="Critical">ยังไม่เคยอ่านทะเบียนจาก SAP ได้ครบ จอต่าง ๆ จึงยังไม่มีข้อมูลทางบัญชี</Strip>;
  if (data.stale) return <Strip design="Critical">ทะเบียนที่แสดงอยู่อ่านเมื่อ {time(data.lastGood)} เก่าเกินหนึ่งวันแล้ว</Strip>;
  return <Strip>ทะเบียนที่แสดงอยู่อ่านเมื่อ {time(data.lastGood)}</Strip>;
}

/** Everybody sees who is waited for. A link is there only for the one who can do something about it. */
const OverdueList = ({ rows, mine }: { rows: Overdue[]; mine: string[] }) => (
  <section className="card sync-block">
    <Title level="H5">เรื่องที่ค้าง</Title>
    <ul className="sync-overdue">
      {rows.map(o => (
        <li key={o.title}>
          <span>{mine.includes(o.who) && o.path !== '/sap/sync'
            ? <a href={o.path} onClick={e => { e.preventDefault(); go(o.path); }}>{o.title}</a> : o.title}</span>
          <span>{o.count} เรื่อง</span>
          <small>{o.who}{o.since && ` · ตั้งแต่ ${time(o.since).slice(0, 10)}`}</small>
        </li>
      ))}
    </ul>
  </section>
);
