// Codes come from SAP and can only be opened here. Rooms belong to AMS and are added here.
import {
  Button, ObjectStatus, Table, TableCell, TableHeaderCell, TableHeaderRow, TableRow, Title,
} from '@ui5/webcomponents-react';
import { useState } from 'react';
import type {
  CodePage, CodeStatus, CostCenterCode, LocationCode, Renamed, Room,
} from '../../../shared/types.ts';
import { api } from '../../api.ts';
import type { PageProps } from '../../pages.ts';
import { go } from '../../router.ts';
import { day, Page, Strip, time, tone, useAction, useLoad, Waiting } from '../../ui.tsx';
import { GoneDialog } from './GoneDialog.tsx';
import { usePoll } from './poll.ts';
import { RoomDialog } from './RoomDialog.tsx';
import './sync.css';
import { failure } from './words.ts';

const NEW: CodeStatus = 'ใหม่ รอเปิดใช้', CLOSED: CodeStatus = 'ปิดไม่ให้เลือก';
const Status = ({ status, onOpen }: { status: CodeStatus; onOpen?: () => void }) => (
  <div className="sync-row">
    <ObjectStatus state={tone(status)}>{status}</ObjectStatus>
    {onOpen && status === NEW && <Button onClick={onOpen}>เปิดใช้</Button>}
  </div>
);
const load = async () => ({ codes: await api.get<CodePage>('/codes'), rooms: await api.get<Room[]>('/rooms') });

/** The auditor sees the same lists without the buttons. */
export function CodesPage({ user }: PageProps) {
  const { data, error, again } = useLoad(load);
  const [place, setPlace] = useState<LocationCode | null>(null);
  const [asking, setAsking] = useState(false);
  const action = useAction();
  const running = data?.codes.lastRun?.running;
  const admin = user.roles.some(r => r.role === 'ผู้ดูแลระบบ AMS');
  usePoll(running, again);
  if (!data) return <Page><Waiting error={error} again={again} /></Page>;

  const { codes, rooms } = data, last = codes.lastRun;
  const gone = last?.error?.startsWith('sync_codes_gone') && last.missing;
  const send = (path: string, body: object) => action.run(async () => { await api.post(path, body); await again(); });
  const open = (code: object) => send('/codes/open', code);
  const read = (missingIsTrue: string[]) => {
    setAsking(false);
    send('/sync', { what: 'codes', missingIsTrue });
  };
  return (
    <Page wide error={action.error || error} footer={admin && <>
      {gone && <Button disabled={running} onClick={() => setAsking(true)}>รหัสถูกลบจริง</Button>}
      <Button disabled={running || action.busy} onClick={() => read([])}>
        {running ? 'กำลังอ่าน' : 'อ่านรหัสจาก SAP ใหม่'}
      </Button>
    </>}>
      <LastRun codes={codes} />
      {codes.plants.filter(p => p.status === NEW).map(p => (
        <section key={p.plant} className="card sync-bar">
          <span>โรงงานใหม่จาก SAP {p.plant} {p.name}</span>
          {admin && <Button onClick={() => open({ plant: p.plant })}>เปิดใช้</Button>}
        </section>
      ))}
      <Locations rows={codes.locations} rooms={rooms} onRoom={admin ? setPlace : undefined}
        onOpen={admin ? l => open({ plant: l.plant, location: l.location }) : undefined} />
      <CostCenters rows={codes.costCenters}
        onOpen={admin ? c => open({ controllingArea: c.controllingArea, costCenter: c.costCenter }) : undefined} />
      {place && <RoomDialog place={place} rooms={rooms.filter(r => r.plant === place.plant && r.location === place.location)}
        onClose={() => { setPlace(null); again(); }} />}
      {asking && gone && <GoneDialog title="รหัสถูกลบจาก SAP จริงหรือไม่" names={gone} onOk={read}
        onClose={() => setAsking(false)}>
        กดอ่านต่อเมื่อทีม SAP ยืนยันแล้วว่ารหัสเหล่านี้ถูกลบ
        AMS จะปิดไม่ให้เลือก ประวัติเก่าที่ใช้รหัสนี้ยังอยู่
      </GoneDialog>}
    </Page>
  );
}

/** Who has just asked the SAP team for a code wants to know whether this reading already had it. */
function LastRun({ codes }: { codes: CodePage }) {
  const { lastRun: r, renamed } = codes;
  if (!r) return <Strip>ยังไม่เคยอ่านรหัสจาก SAP รอบแรกเริ่มเองเวลา 05:00</Strip>;
  if (r.error) {
    const { repair, detail } = failure(r.error);
    return <Strip design="Negative">อ่านรหัสเมื่อ {time(r.startedAt)} ไม่สำเร็จ {repair}<small>{detail}</small></Strip>;
  }
  return (
    <Strip>
      อ่านจาก SAP ล่าสุด {time(r.startedAt)} {waiting(codes)}
      {renamed.map(n => newName(n, r.startedAt)).map(line => <small key={line}>{line}</small>)}
    </Strip>
  );
}
/** What still has to be opened, whatever kind of code it is: its button may stand far below. */
function waiting({ plants, locations, costCenters }: CodePage): string {
  const kinds: [string, { status: CodeStatus }[]][] =
    [['โรงงาน', plants], ['ที่ตั้ง', locations], [' cost center ', costCenters]];
  const parts = kinds.map(([kind, all]) => [kind, all.filter(c => c.status === NEW).length])
    .filter(([, n]) => n).map(([kind, n]) => `${kind}ใหม่รอเปิดใช้ ${n} รหัส`);
  return parts.length ? 'มี' + parts.join(' และ') : 'ไม่มีรหัสรอเปิดใช้';
}
/** ที่ตั้ง WELD (1000) เปลี่ยนชื่อจาก ... เป็น ... A cost center may get its new name on a later day. */
function newName(n: Renamed, read: string): string {
  const which = [n.what, n.code, n.plant && `(${n.plant})`].filter(Boolean).join(' ');
  const later = n.validFrom && n.validFrom > read ? ` ตั้งแต่ ${day(n.validFrom)}` : '';
  return `${which} เปลี่ยนชื่อจาก ${n.from} เป็น ${n.to}${later}`;
}

const Locations = ({ rows, rooms, onOpen, onRoom }: {
  rows: LocationCode[]; rooms: Room[]; onOpen?: (l: LocationCode) => void; onRoom?: (l: LocationCode) => void;
}) => (
  <section className="card sync-block">
    <Title>ที่ตั้ง ({rows.length})</Title>
    <Table overflowMode="Popin" headerRow={
      <TableHeaderRow>
        <TableHeaderCell width="5rem">Plant</TableHeaderCell>
        <TableHeaderCell width="8rem">ที่ตั้ง</TableHeaderCell>
        <TableHeaderCell minWidth="12rem">ชื่อจาก SAP</TableHeaderCell>
        <TableHeaderCell minWidth="15rem">ห้องใน AMS</TableHeaderCell>
        <TableHeaderCell width="6rem" horizontalAlign="End">ของ (ชิ้น)</TableHeaderCell>
        <TableHeaderCell width="15rem">สถานะ</TableHeaderCell>
      </TableHeaderRow>}>
      {rows.map(l => (
        <TableRow key={`${l.plant} ${l.location}`} rowKey={`${l.plant} ${l.location}`}>
          <TableCell>{l.plant}</TableCell>
          <TableCell><b>{l.location}</b></TableCell>
          <TableCell>{l.name}</TableCell>
          <TableCell><div className="sync-row">
            {rooms.filter(r => r.plant === l.plant && r.location === l.location).map(r => r.room).join(', ') || '-'}
            {onRoom && l.status !== CLOSED && <Button design="Transparent" onClick={() => onRoom(l)}>เพิ่มห้อง</Button>}
          </div></TableCell>
          <TableCell><Items place={l} /></TableCell>
          <TableCell><Status status={l.status} onOpen={onOpen && (() => onOpen(l))} /></TableCell>
        </TableRow>
      ))}
    </Table>
  </section>
);
/** Things that still stand at a place SAP does not know any more have to be moved, so the number leads to them. */
function Items({ place: l }: { place: LocationCode }) {
  const path = '/items?' + new URLSearchParams({ plant: l.plant, location: l.location });
  return l.items ? <a href={path} onClick={e => { e.preventDefault(); go(path); }}>{l.items}</a> : 0;
}

const CostCenters = ({ rows, onOpen }: { rows: CostCenterCode[]; onOpen?: (c: CostCenterCode) => void }) => (
  <section className="card sync-block">
    <Title>Cost center ({rows.length})</Title>
    <Table overflowMode="Popin" headerRow={
      <TableHeaderRow>
        <TableHeaderCell width="8rem">รหัส</TableHeaderCell>
        <TableHeaderCell minWidth="12rem">ชื่อจาก SAP</TableHeaderCell>
        <TableHeaderCell width="15rem">สถานะ</TableHeaderCell>
      </TableHeaderRow>}>
      {rows.map(c => (
        <TableRow key={c.controllingArea + c.costCenter} rowKey={c.controllingArea + c.costCenter}>
          <TableCell><b>{c.costCenter.replace(/^0+/, '')}</b></TableCell>
          <TableCell>{c.name}</TableCell>
          <TableCell><Status status={c.status} onOpen={onOpen && (() => onOpen(c))} /></TableCell>
        </TableRow>
      ))}
    </Table>
  </section>
);
