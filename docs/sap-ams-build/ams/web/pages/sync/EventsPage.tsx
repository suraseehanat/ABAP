// What was different in SAP from one reading to the next. The filter stands in the address, like in the list of items.
import {
  Button, DatePicker, Label, Option, Select, Table, TableCell, TableHeaderCell, TableHeaderRow, TableRow, Title,
} from '@ui5/webcomponents-react';
import { EVENT_KINDS, type SapEventList, type SapEventRow } from '../../../shared/types.ts';
import { api } from '../../api.ts';
import type { PageProps } from '../../pages.ts';
import { go } from '../../router.ts';
import { assetNo, day, Empty, money, Page, time, useLoad, Waiting } from '../../ui.tsx';
import './sync.css';
import { FIELD, nextStep, shortAsset, shown } from './words.ts';

export function EventsPage({ query }: PageProps) {
  const { page = '1', ...filter } = Object.fromEntries(query), at = Number(page) || 1;
  const change = (to: Record<string, string>) =>
    go('/sap/events?' + new URLSearchParams(Object.entries({ ...filter, ...to }).filter(([, v]) => v)), true);
  const { data, error, again } = useLoad(
    () => api.get<SapEventList>('/events?' + new URLSearchParams({ ...filter, page: String(at) })), [query.toString()]);
  return (
    <Page wide error={error}>
      <Filter filter={filter} onChange={change} />
      {!data ? error ? <Button onClick={again}>ลองใหม่</Button> : <Waiting />
        : !data.total ? <Empty title="ไม่มีอะไรเปลี่ยนใน SAP ตามที่เลือก" hint="ขยายช่วงวันที่ หรือเลือกทุกเรื่อง" />
          : <section className="card sync-block">
            <Title level="H5">{data.total} เรื่อง</Title>
            <EventTable events={data.events} />
            {data.total > data.pageSize && <div className="sync-bar">
              <span>หน้า {at} จาก {Math.ceil(data.total / data.pageSize)}</span>
              <Button disabled={at <= 1} onClick={() => change({ page: String(at - 1) })}>ใหม่กว่า</Button>
              <Button disabled={at * data.pageSize >= data.total}
                onClick={() => change({ page: String(at + 1) })}>เก่ากว่า</Button>
            </div>}
          </section>}
    </Page>
  );
}

const DAY = /^(\d{4}-\d\d-\d\d)?$/;                   // a date, or nothing any more
type Chosen = Record<string, string>;
function Filter({ filter, onChange }: { filter: Chosen; onChange: (to: Chosen) => void }) {
  const picker = (id: 'from' | 'to', label: string) => (
    <div>
      <Label for={id}>{label}</Label>
      <DatePicker id={id} value={filter[id] ?? ''} valueFormat="yyyy-MM-dd" displayFormat="dd.MM.yyyy"
        primaryCalendarType="Gregorian" placeholder="31.12.2027"
        onChange={e => { if (DAY.test(e.detail.value)) onChange({ [id]: e.detail.value }); }} />
    </div>
  );
  return (
    <section className="card sync-filter">
      {picker('from', 'พบตั้งแต่วันที่')}
      {picker('to', 'ถึงวันที่')}
      <div>
        <Label for="kind">เรื่อง</Label>
        <Select id="kind" onChange={e => onChange({ kind: (e.detail.selectedOption as HTMLElement).dataset.kind! })}>
          <Option data-kind="" selected={!filter.kind}>ทุกเรื่อง</Option>
          {EVENT_KINDS.map(k => <Option key={k} data-kind={k} selected={k === filter.kind}>{k}</Option>)}
        </Select>
      </div>
    </section>
  );
}

function EventTable({ events }: { events: SapEventRow[] }) {
  const amounts = events.some(e => 'amount' in e);     // the server leaves them out for people who may not see them
  return (
    <Table overflowMode="Popin" headerRow={
      <TableHeaderRow>
        <TableHeaderCell width="7rem">พบเมื่อ</TableHeaderCell>
        <TableHeaderCell minWidth="13rem">ทะเบียน</TableHeaderCell>
        <TableHeaderCell minWidth="10rem">เรื่อง</TableHeaderCell>
        <TableHeaderCell minWidth="8rem">เดิม</TableHeaderCell>
        <TableHeaderCell minWidth="8rem">ใหม่</TableHeaderCell>
        {amounts && <TableHeaderCell width="8.5rem" horizontalAlign="End">ราคาทุน</TableHeaderCell>}
        <TableHeaderCell minWidth="11rem">ทำต่อ</TableHeaderCell>
      </TableHeaderRow>}>
      {events.map(e => (
        <TableRow key={e.eventId} rowKey={String(e.eventId)}>
          <TableCell>{time(e.foundAt).slice(0, 10)}</TableCell>
          <TableCell><Asset event={e} /></TableCell>
          <TableCell><div className="sync-two">
            {e.kind}{e.field && !e.kind.startsWith(FIELD[e.field]) && <small>{FIELD[e.field]}</small>}
          </div></TableCell>
          <TableCell>{shown(e.from, e.field)}</TableCell>
          <TableCell>{e.kind === 'ทะเบียนใหม่' ? <Origin event={e} /> : shown(e.to, e.field)}</TableCell>
          {amounts && <TableCell>{money(e.amount) || '-'}</TableCell>}
          <TableCell>{nextStep(e) || '-'}</TableCell>
        </TableRow>
      ))}
    </Table>
  );
}
/** The number leads to the one item that uses it, or to the list when many share it. */
function Asset({ event: e }: { event: SapEventRow }) {
  const path = e.itemId ? `/items/${e.itemId}` : `/items?q=${assetNo(e)}`;
  return (
    <div className="sync-two">
      {e.items ? <a href={path} onClick={x => { x.preventDefault(); go(path); }}>{assetNo(e)}</a> : assetNo(e)}
      <small>{e.description}</small>
    </div>
  );
}
const Origin = ({ event: e }: { event: SapEventRow }) => (
  <div className="sync-two">
    {e.to ? `มาจาก ${shortAsset(e.to)}` : e.eventDate ? 'มีมูลค่าแล้ว' : 'ยังไม่มีมูลค่า'}
    {e.eventDate && <small>รับมูลค่า {day(e.eventDate)}</small>}
  </div>
);
