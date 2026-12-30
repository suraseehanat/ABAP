// The queue to SAP. What a person has to repair stands on top, then what waits, then what is done.
import { Button, DatePicker, Label, Option, Select, Title } from '@ui5/webcomponents-react';
import type { OutboxPage as Data } from '../../../shared/types.ts';
import { api } from '../../api.ts';
import type { PageProps } from '../../pages.ts';
import { go } from '../../router.ts';
import { Empty, Page, Strip, time, useLoad, Waiting } from '../../ui.tsx';
import { Freezes } from './Freezes.tsx';
import { OutboxTable } from './OutboxTable.tsx';

const STATES = {
  '': 'ทุกสถานะ', 'SAP ไม่รับ': 'SAP ไม่รับ', 'รอส่ง': 'รอส่ง', late: 'รอส่งเกิน 1 ชั่วโมง',
  'ส่งแล้ว': 'ส่งแล้ว', 'ยกเลิก': 'ยกเลิก',
};
type Filter = Record<string, string>;
const DAY = /^(\d{4}-\d\d-\d\d)?$/;                // the picker's own "valid" says no to every date that was typed

export function OutboxPage({ user, query }: PageProps) {
  const { page = '1', ...filter } = Object.fromEntries(query), at = Number(page) || 1;
  const change = (to: Filter) =>
    go('/sap/outbox?' + new URLSearchParams(Object.entries({ ...filter, ...to }).filter(([, v]) => v)), true);
  const { data, error, again } = useLoad(
    () => api.get<Data>('/outbox?' + new URLSearchParams({ ...filter, page: String(at) })), [query.toString()]);
  if (!data) return <Page error={error}>{error ? <Button onClick={again}>ลองใหม่</Button> : <Waiting />}</Page>;
  return (
    <Page wide error={error}>
      <Freezes freezes={data.freezes} admin={user.roles.some(r => r.role === 'ผู้ดูแลระบบ AMS')} onChange={again} />
      <Rounds data={data} />
      <FilterBar filter={filter} onChange={change} />
      <section className="card queue">
        <Title level="H5">รายการ ({data.total})</Title>
        {data.rows.length ? <OutboxTable rows={data.rows} />
          : <Empty title="ไม่มีรายการตามที่เลือก"
            hint="รายการเกิดเองเมื่อมีคนรับของที่ย้าย แก้ serial number หรือปิดรอบตรวจนับ" />}
        {data.total > data.pageSize && <div className="queue-bar">
          <span>หน้า {at} จาก {Math.ceil(data.total / data.pageSize)}</span>
          <Button disabled={at <= 1} onClick={() => change({ page: String(at - 1) })}>ก่อนหน้า</Button>
          <Button disabled={at * data.pageSize >= data.total} onClick={() => change({ page: String(at + 1) })}>ถัดไป</Button>
        </div>}
      </section>
    </Page>
  );
}

/** Does the sender work? When its last round is old, repairing single messages helps nobody. */
function Rounds({ data: { counts, lastRound, nextRound, standsStill } }: { data: Data }) {
  if (standsStill) return <Strip design="Critical">
    {lastRound ? `ตัวส่งหยุดอยู่ รอบล่าสุดคือ ${time(lastRound)}` : 'ตัวส่งยังไม่เคยทำงาน'}
    {' '}ให้ทีมที่ดูแลเซิร์ฟเวอร์ดูว่างานตั้งเวลาของ AMS เปิดอยู่
  </Strip>;
  const sum = (['SAP ไม่รับ', 'รอส่ง', 'ส่งแล้ว'] as const).map(s => `${s} ${counts[s] ?? 0}`).join(' · ');
  return <Strip>{sum} · รอบล่าสุด {time(lastRound)} · รอบต่อไป {time(nextRound).slice(-5)}</Strip>;
}

function FilterBar({ filter, onChange }: { filter: Filter; onChange: (to: Filter) => void }) {
  const picker = (id: 'from' | 'to', label: string) => (
    <div>
      <Label for={id}>{label}</Label>
      <DatePicker id={id} value={filter[id] ?? ''} valueFormat="yyyy-MM-dd" displayFormat="dd.MM.yyyy"
        primaryCalendarType="Gregorian" placeholder="31.12.2027"
        onChange={e => { if (DAY.test(e.detail.value)) onChange({ [id]: e.detail.value }); }} />
    </div>
  );
  return (
    <section className="card queue-filter">
      <div>
        <Label for="status">สถานะ</Label>
        <Select id="status" onChange={e => onChange({ status: (e.detail.selectedOption as HTMLElement).dataset.status! })}>
          {Object.entries(STATES).map(([s, text]) =>
            <Option key={s} data-status={s} selected={s === (filter.status ?? '')}>{text}</Option>)}
        </Select>
      </div>
      {picker('from', 'มีผลตั้งแต่วันที่')}
      {picker('to', 'ถึงวันที่')}
    </section>
  );
}
