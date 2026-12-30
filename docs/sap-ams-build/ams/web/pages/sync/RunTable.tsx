// The runs, the newest first. A run that failed says what to do about it, and keeps the text of SAP for the experts.
import { ObjectStatus, Table, TableCell, TableHeaderCell, TableHeaderRow, TableRow } from '@ui5/webcomponents-react';
import type { SyncRunRow } from '../../../shared/types.ts';
import { go } from '../../router.ts';
import { time } from '../../ui.tsx';
import { failure, whatWasRead } from './words.ts';

export const RunTable = ({ runs }: { runs: SyncRunRow[] }) => (
  <Table overflowMode="Popin" headerRow={
    <TableHeaderRow>
      <TableHeaderCell width="4.5rem">รอบ</TableHeaderCell>
      <TableHeaderCell width="9.5rem">เริ่ม</TableHeaderCell>
      <TableHeaderCell minWidth="13rem">สิ่งที่อ่าน</TableHeaderCell>
      <TableHeaderCell width="7rem" horizontalAlign="End">จำนวนที่อ่าน</TableHeaderCell>
      <TableHeaderCell width="5.5rem" horizontalAlign="End">เปลี่ยน</TableHeaderCell>
      <TableHeaderCell minWidth="22rem">ผล</TableHeaderCell>
    </TableHeaderRow>}>
    {runs.map(r => (
      <TableRow key={r.runId} rowKey={String(r.runId)}>
        <TableCell>{r.runId}</TableCell>
        <TableCell>{time(r.startedAt)}</TableCell>
        <TableCell>{whatWasRead(r)}</TableCell>
        <TableCell>{r.readCount ?? '-'}</TableCell>
        <TableCell><Changed run={r} /></TableCell>
        <TableCell><Result run={r} /></TableCell>
      </TableRow>
    ))}
  </Table>
);

/** The number leads to the events of that day. Codes and posted values have none. */
function Changed({ run: r }: { run: SyncRunRow }) {
  if (!r.changedCount || (r.mode !== 'master' && r.mode !== 'single')) return r.changedCount ?? '-';
  const day = new Intl.DateTimeFormat('en-CA', { timeZone: 'Asia/Bangkok' }).format(new Date(r.startedAt));
  const path = `/sap/events?from=${day}&to=${day}`;
  return <a href={path} onClick={e => { e.preventDefault(); go(path); }}>{r.changedCount}</a>;
}
function Result({ run: r }: { run: SyncRunRow }) {
  if (r.running) return <ObjectStatus state="Information">กำลังอ่าน</ObjectStatus>;
  const error = r.error ?? (r.finishedAt ? null : 'sync_crashed');
  if (!error) return <ObjectStatus state="Positive">ครบ</ObjectStatus>;
  const { repair, detail } = failure(error);
  return (
    <div className="sync-failed">
      <ObjectStatus state="Negative">ไม่สำเร็จ</ObjectStatus>
      <span>{repair}</span>
      {detail && <small>{detail}</small>}
    </div>
  );
}
