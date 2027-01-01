// Posted values of a period: accounting confirms, AMS reads and compares, accounting publishes.
import {
  Button, ObjectStatus, Option, Select, Table, TableCell, TableHeaderCell, TableHeaderRow, TableRow, Title,
} from '@ui5/webcomponents-react';
import { useState } from 'react';
import { say } from '../../../shared/messages.ts';
import type { PeriodKey, PeriodPage, PeriodView } from '../../../shared/types.ts';
import { api } from '../../api.ts';
import type { PageProps } from '../../pages.ts';
import {
  Card, day, Empty, money, Page, Strip, time, tone, useAction, useLoad, Waiting,
} from '../../ui.tsx';
import { ConfirmDialog } from './ConfirmDialog.tsx';
import { usePoll } from './poll.ts';
import './sync.css';
import { className, failure, periodName } from './words.ts';

const keyOf = ({ company, year, period }: PeriodKey): PeriodKey => ({ company, year, period });

export function ValuesPage({ user }: PageProps) {
  const [chosen, setChosen] = useState('');
  const [form, setForm] = useState<{ period: PeriodKey; amounts: Record<string, string> } | null>(null);
  const { data, error, again } = useLoad(() => api.get<PeriodPage>('/periods'));
  const action = useAction();
  usePoll(data?.periods.some(p => p.run?.running), again);
  if (!data) return <Page><Waiting error={error} again={again} /></Page>;

  const view = data.periods.find(p => periodName(p) === chosen) ?? data.periods[0];
  const accounting = user.roles.some(r => r.role === 'บัญชีสินทรัพย์');
  const send = (path: string, p: PeriodKey) => action.run(async () => { await api.post(path, keyOf(p)); await again(); });
  const correct = (v: PeriodView) =>
    setForm({ period: keyOf(v), amounts: Object.fromEntries(v.lines.map(l => [l.assetClass, money(l.confirmed)])) });
  const done = (p: PeriodKey) => { setForm(null); setChosen(periodName(p)); again(); };
  return (
    <Page wide error={action.error || error} footer={accounting && view && <>
      <Button disabled={view.run?.running} onClick={() => correct(view)}>แก้ยอดที่ยืนยัน</Button>
      {view.status !== 'เผยแพร่แล้ว' && <Button disabled={view.run?.running || action.busy}
        onClick={() => send('/periods', view)}>
        {view.run?.running ? 'กำลังอ่าน' : 'อ่านใหม่'}
      </Button>}
      {view.status === 'รอเผยแพร่' && <Button design="Emphasized" disabled={view.run?.running || action.busy}
        onClick={() => send('/periods/publish', view)}>เผยแพร่</Button>}
    </>}>
      <Next page={data} onConfirm={accounting ? () => setForm({ period: keyOf(data.next), amounts: {} }) : undefined} />
      {view ? <>
        {data.periods.length > 1 && <div className="sync-bar">
          <Select accessibleName="งวด"
            onChange={e => setChosen((e.detail.selectedOption as HTMLElement).dataset.period!)}>
            {data.periods.map(p => (
              <Option key={periodName(p)} data-period={periodName(p)} selected={p === view}>งวด {periodName(p)}</Option>
            ))}
          </Select>
        </div>}
        <Period view={view} />
      </> : <Empty title="ยังไม่มีงวดที่ยืนยัน" hint="จอต่าง ๆ จะแสดงแผนสิ้นปีไปก่อน จนกว่าจะเผยแพร่งวดแรก" />}
      {form && <ConfirmDialog {...form} classes={data.classes} onClose={() => setForm(null)} onDone={done} />}
    </Page>
  );
}

/** The period that comes next stands on top until it is confirmed: nobody else reminds accounting of it. */
function Next({ page: { next, classes }, onConfirm }: { page: PeriodPage; onConfirm?: () => void }) {
  if (!classes.length)
    return <Strip design="Critical">ยังไม่เคยอ่านทะเบียนจาก SAP จึงยังยืนยันงวดไม่ได้ แจ้งผู้ดูแลระบบ AMS</Strip>;
  return (
    <section className="card sync-bar">
      <span>{next.open ? `งวด ${periodName(next)} ยังไม่ได้ยืนยัน`
        : `งวดถัดไปคือ ${periodName(next)} ยืนยันได้ตั้งแต่ ${day(next.from)}`}</span>
      {next.open && onConfirm && <Button onClick={onConfirm}>ยืนยันงวด {periodName(next)}</Button>}
    </section>
  );
}

function Period({ view: v }: { view: PeriodView }) {
  const running = v.run?.running, failed = !running && v.run?.error ? failure(v.run.error) : null;
  return (
    <>
      <div className="sync-facts"><Card title={`งวด ${periodName(v)}`} rows={[
        ['สถานะ',
          <ObjectStatus state={tone(v.status)}>{running ? 'กำลังอ่าน' : v.status}</ObjectStatus>],
        ['มูลค่า ณ วันที่', day(v.valueDate)],
        ['ขอบเขต', `Company code ${v.company} · area ${v.area}`],
        ['บัญชียืนยัน', `${time(v.confirmedAt)} โดย${v.confirmedBy}`],
        ['อ่านจาก SAP', time(v.readAt)],
        ['เผยแพร่', time(v.publishedAt)],
      ]} /></div>
      {failed && <Strip design="Negative">{say(failed.code)}<small>{failed.detail}</small></Strip>}
      {!running && <Advice view={v} />}
      {!running && v.withoutCosts.length > 0 && <Strip design="Critical">
        ทะเบียนนี้มีมูลค่าสุทธิแต่ไม่มีราคาทุน ตารางข้างล่างเทียบแค่ค่าเสื่อม จึงไม่ขึ้นเป็นยอดต่าง
        ให้บัญชีดูใน AW01N
        <small>{v.withoutCosts.join(', ')}</small>
      </Strip>}
      {v.readAt && <Lines view={v} />}
    </>
  );
}
/** What the status means for the other pages. */
function Advice({ view: v }: { view: PeriodView }) {
  if (v.status === 'ยอดไม่ตรง') return <Strip design="Critical">
    ยอดจาก SAP ไม่เท่ากับที่ยืนยัน จออื่นยังแสดงงวดก่อน ดูกลุ่มที่ต่างใน AW01N
    ถ้าบัญชีใส่ยอดผิดให้แก้ยอดที่ยืนยัน ถ้า SAP เพิ่งลงเพิ่มให้อ่านใหม่
  </Strip>;
  if (v.status === 'รอเผยแพร่') return <Strip>ยอดตรงทุกกลุ่ม จออื่นยังแสดงงวดก่อนจนกว่าจะกดเผยแพร่</Strip>;
  if (v.status === 'รออ่าน' && v.publishedAt)
    return <Strip>ยืนยันใหม่แล้วแต่ยังไม่ได้อ่าน จออื่นยังแสดงยอดที่เผยแพร่เมื่อ {time(v.publishedAt)}</Strip>;
  return null;
}

function Lines({ view: v }: { view: PeriodView }) {
  const total = (field: 'read' | 'confirmed' | 'difference') =>
    String(v.lines.reduce((sum, l) => sum + Math.round(Number(l[field]) * 100), 0) / 100);     // satang are whole numbers
  const rows = [
    ...v.lines.map(l => ({ ...l, name: className(l.assetClass) })),
    { name: 'รวม', assets: v.lines.reduce((sum, l) => sum + l.assets, 0),
      read: total('read'), confirmed: total('confirmed'), difference: total('difference') },
  ];
  return (
    <section className="card sync-block">
      <Title>ค่าเสื่อมของงวด แยกตามกลุ่ม</Title>
      <Table overflowMode="Popin" headerRow={
        <TableHeaderRow>
          <TableHeaderCell minWidth="12rem">กลุ่ม</TableHeaderCell>
          <TableHeaderCell width="6rem" horizontalAlign="End">ทะเบียน</TableHeaderCell>
          <TableHeaderCell minWidth="9rem" horizontalAlign="End">ยอดที่อ่าน</TableHeaderCell>
          <TableHeaderCell minWidth="9rem" horizontalAlign="End">บัญชียืนยัน</TableHeaderCell>
          <TableHeaderCell minWidth="9rem" horizontalAlign="End">ต่าง</TableHeaderCell>
        </TableHeaderRow>}>
        {rows.map(l => (
          <TableRow key={l.name} rowKey={l.name} className={l.name === 'รวม' ? 'sync-total' : undefined}>
            <TableCell>{l.name}</TableCell>
            <TableCell>{l.assets}</TableCell>
            <TableCell>{money(l.read)}</TableCell>
            <TableCell>{money(l.confirmed)}</TableCell>
            <TableCell>
              <ObjectStatus state={Number(l.difference) ? 'Negative' : 'Positive'}>{money(l.difference)}</ObjectStatus>
            </TableCell>
          </TableRow>
        ))}
      </Table>
    </section>
  );
}
