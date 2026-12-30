// Codes come from SAP and can only be opened here. Rooms belong to AMS and are added here.
import {
  Button, ObjectStatus, Table, TableCell, TableHeaderCell, TableHeaderRow, TableRow, Title,
} from '@ui5/webcomponents-react';
import { useState } from 'react';
import type { CodePage, CodeStatus, CostCenterCode, LocationCode, Room } from '../../../shared/types.ts';
import { api } from '../../api.ts';
import type { PageProps } from '../../pages.ts';
import { go } from '../../router.ts';
import { Page, Strip, time, useAction, useLoad, Waiting } from '../../ui.tsx';
import { usePoll } from './poll.ts';
import { RoomDialog } from './RoomDialog.tsx';
import './sync.css';
import { failure } from './words.ts';

const NEW: CodeStatus = 'ใหม่ รอเปิดใช้', CLOSED: CodeStatus = 'ปิดไม่ให้เลือก';
const Status = ({ status, onOpen }: { status: CodeStatus; onOpen?: () => void }) => (
  <div className="sync-row">
    <ObjectStatus state={status === NEW ? 'Critical' : status === CLOSED ? 'None' : 'Positive'}>{status}</ObjectStatus>
    {onOpen && status === NEW && <Button onClick={onOpen}>เปิดใช้</Button>}
  </div>
);
const load = async () => ({ codes: await api.get<CodePage>('/codes'), rooms: await api.get<Room[]>('/rooms') });

/** The auditor sees the same lists without the buttons. */
export function CodesPage({ user }: PageProps) {
  const { data, error, again } = useLoad(load);
  const [place, setPlace] = useState<LocationCode | null>(null);
  const action = useAction();
  const running = data?.codes.lastRun?.running;
  const admin = user.roles.some(r => r.role === 'ผู้ดูแลระบบ AMS');
  usePoll(running, again);
  if (!data) return <Page><Waiting error={error} again={again} /></Page>;

  const { codes, rooms } = data;
  const send = (path: string, body: object) => action.run(async () => { await api.post(path, body); await again(); });
  const open = (code: object) => send('/codes/open', code);
  return (
    <Page wide error={action.error || error} footer={admin &&
      <Button disabled={running || action.busy} onClick={() => send('/sync', { what: 'codes' })}>
        {running ? 'กำลังอ่าน' : 'อ่านรหัสจาก SAP ใหม่'}
      </Button>}>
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
        onClose={() => setPlace(null)} onDone={() => { setPlace(null); again(); }} />}
    </Page>
  );
}

/** Who has just asked the SAP team for a code wants to know whether this reading already had it. */
function LastRun({ codes: { lastRun: r, locations, renamed } }: { codes: CodePage }) {
  if (!r) return <Strip>ยังไม่เคยอ่านรหัสจาก SAP รอบแรกเริ่มเองเวลา 05:00</Strip>;
  if (r.error) {
    const { repair, detail } = failure(r.error);
    return <Strip design="Negative">อ่านรหัสเมื่อ {time(r.startedAt)} ไม่สำเร็จ {repair}<small>{detail}</small></Strip>;
  }
  const waiting = locations.filter(l => l.status === NEW).length;
  return (
    <Strip>
      อ่านจาก SAP ล่าสุด {time(r.startedAt)} {waiting ? `มีที่ตั้งใหม่รอเปิดใช้ ${waiting} รหัส` : 'ไม่มีรหัสรอเปิดใช้'}
      {renamed.map(n => <small key={n.code}>{n.code} เปลี่ยนชื่อจาก {n.from} เป็น {n.to}</small>)}
    </Strip>
  );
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
  const path = `/items?location=${l.location}`;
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
        <TableRow key={c.costCenter} rowKey={c.costCenter}>
          <TableCell><b>{c.costCenter.replace(/^0+/, '')}</b></TableCell>
          <TableCell>{c.name}</TableCell>
          <TableCell><Status status={c.status} onOpen={onOpen && (() => onOpen(c))} /></TableCell>
        </TableRow>
      ))}
    </Table>
  </section>
);
