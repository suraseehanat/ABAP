// The list of tag numbers: what each one is for, how often it was printed, and whether the label is really on the thing.
import { Button, CheckBox, Table, TableCell, TableHeaderCell, TableHeaderRow, TableRow, Text } from '@ui5/webcomponents-react';
import type { TagRow } from '../../../shared/types.ts';
import { day, Empty, place } from '../../ui.tsx';

export function TagTable({ labels, chosen, onChoose, onClose }: {
  labels: TagRow[]; chosen: TagRow[] | null;          // null: this user may look but not print
  onChoose: (labels: TagRow[]) => void; onClose: (label: TagRow) => void;
}) {
  if (!labels.length) return <Empty title="ไม่มีป้ายในรายการนี้" hint="ดูรายการอื่น หรือจองเลขใหม่" />;
  const free = labels.filter(l => l.print);
  const has = (l: TagRow) => !!chosen?.some(c => c.tagNo === l.tagNo);
  const toggle = (l: TagRow) => onChoose(has(l) ? chosen!.filter(c => c.tagNo !== l.tagNo) : [...chosen!, l]);
  return (
    <Table overflowMode="Popin" headerRow={
      <TableHeaderRow>
        {chosen && <TableHeaderCell width="4rem">
          <CheckBox accessibleName="เลือกทั้งหมด" disabled={!free.length} checked={free.length > 0 && free.every(has)}
            onChange={e => onChoose(e.target.checked ? free : [])} />
        </TableHeaderCell>}
        <TableHeaderCell width="8rem">เลขป้าย</TableHeaderCell>
        <TableHeaderCell minWidth="13rem">ของ</TableHeaderCell>
        <TableHeaderCell width="8.5rem">ที่ตั้ง</TableHeaderCell>
        <TableHeaderCell width="8.5rem">พิมพ์ล่าสุด</TableHeaderCell>
        <TableHeaderCell width="7rem">รูปหลังติด</TableHeaderCell>
      </TableHeaderRow>}>
      {labels.map(l => (
        <TableRow key={l.tagNo} rowKey={l.tagNo}>
          {chosen && <TableCell>
            <CheckBox accessibleName={`เลือก ${l.tagNo}`} disabled={!l.print} checked={has(l)} onChange={() => toggle(l)} />
          </TableCell>}
          <TableCell><Text>{l.tagNo}</Text></TableCell>
          <TableCell><Purpose label={l} onClose={() => onClose(l)} /></TableCell>
          <TableCell><Text>{place(l)}</Text></TableCell>
          <TableCell><Text>{l.copyNo ? `ใบที่ ${l.copyNo} ${day(l.printedAt)}` : '-'}</Text></TableCell>
          <TableCell><Text>{l.photoOn ? day(l.photoOn) : l.copyNo ? 'ยังไม่มี' : '-'}</Text></TableCell>
        </TableRow>
      ))}
    </Table>
  );
}

/** Only a number without a thing is closed here. The number of a sold thing is closed with its request. */
const Purpose = ({ label: l, onClose }: { label: TagRow; onClose: () => void }) =>
  l.closedOn ? <Text>ปิดเลข {day(l.closedOn)} {l.closedReason}</Text>
    : l.name ? <Text>{l.name}</Text>
      : <span className="tag-purpose">
        <Text>จองให้ {l.reservedFor}</Text>
        {l.close && <Button design="Transparent" onClick={onClose}>ปิดเลข</Button>}
      </span>;
