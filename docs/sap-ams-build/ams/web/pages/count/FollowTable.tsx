import { Link, ObjectStatus, Table, TableCell, TableRow, Title } from '@ui5/webcomponents-react';
import { useState } from 'react';
import type { CountFollow, RoundView, User } from '../../../shared/types.ts';
import { day, tone } from '../../ui.tsx';
import { heads, rowOf, Two, type Head } from './cells.tsx';
import { FollowDialog } from './FollowDialog.tsx';

const HEADS: Head[] = [
  ['ของ', '15rem', '30%'], ['ผล', '7rem', '12%'], ['คนตาม', '12rem'],
  ['ครบกำหนด', '7rem', '12%'], ['ความคืบหน้า', '14rem', '28%'],
];

/** Everything whose result is not ตรง, with one name and one day for each matter. */
export function FollowTable({ round, user, onChange }: { round: RoundView; user: User; onChange: () => Promise<void> }) {
  const [open, setOpen] = useState<CountFollow[]>();
  const rows = groups(round.follow);
  return <>
    <Title level="H4">{round.missing.open ? `ต้องตาม (${round.missing.open} ชิ้น)` : 'ตามครบแล้ว'}</Title>
    <Table overflowMode="Popin" onRowClick={e => setOpen(rows[rowOf(e)])} headerRow={heads(HEADS)}>
      {rows.map((group, n) => {
        const [f] = group;
        return (
          <TableRow key={f.lineId} rowKey={f.lineId} data-n={n} interactive>
            <TableCell><Two small={group.map(x => x.tagNo ?? 'ไม่มีป้าย').join(', ')}>
              <Link onClick={() => setOpen(group)}>{f.name}{group.length > 1 && ` ${group.length} ชิ้น`}</Link>
            </Two></TableCell>
            <TableCell><ObjectStatus state={tone(f.result)}>{f.result}</ObjectStatus></TableCell>
            <TableCell>{f.who}</TableCell>
            <TableCell>{f.answer ? '-' : day(f.due)}</TableCell>
            <TableCell>{f.answer ? <ObjectStatus state="Positive">{f.answer}</ObjectStatus> : progress(f)}</TableCell>
          </TableRow>
        );
      })}
    </Table>
    {open && <FollowDialog round={round} lines={open} user={user} onClose={() => setOpen(undefined)} onChange={onChange} />}
  </>;
}

/** Five chairs that were lost together are one matter with one person, so they are one row. */
function groups(lines: CountFollow[]): CountFollow[][] {
  const same = (f: CountFollow) => [
    f.itemId ? f.name : f.lineId, f.result, f.who, f.answer, f.request?.requestNo, f.notes[0]?.note,
    f.want?.location, f.found.location, f.files.length > 0,
  ].join('|');
  const found = new Map<string, CountFollow[]>();
  for (const f of lines) found.set(same(f), [...found.get(same(f)) ?? [], f]);
  return [...found.values()];
}
function progress(f: CountFollow) {
  if (f.request) return `${f.request.requestNo} รออนุมัติ`;
  return f.notes[0]?.note ?? (f.files.length ? 'มีรูปแล้ว รอตรวจ' : 'ยังไม่มีใครเริ่มตาม');
}
