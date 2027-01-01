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

/** One matter has one person: a keeper by name, or whoever does the job of accounting. */
export const waitsFor = (user: User, f: CountFollow) =>
  !f.answer && (f.who === user.name || user.roles.some(r => r.role === f.who));

/** Everything whose result is not ตรง, with one name and one day for each matter. What this user has to follow comes first. */
export function FollowTable({ round, user, onChange }: { round: RoundView; user: User; onChange: () => Promise<void> }) {
  const [open, setOpen] = useState<CountFollow[]>();
  const stateOf = (f: CountFollow) => f.answer ? 'ตามแล้ว' : waitsFor(user, f) ? 'รอคุณตาม' : 'รอคนอื่นตาม';
  return <>
    {['รอคุณตาม', 'รอคนอื่นตาม', 'ตามแล้ว'].map(state =>
      <Matters key={state} state={state} lines={round.follow.filter(f => stateOf(f) === state)} onOpen={setOpen} />)}
    {open && <FollowDialog round={round} lines={open} user={user} onClose={() => setOpen(undefined)} onChange={onChange} />}
  </>;
}
function Matters({ state, lines, onOpen }: { state: string; lines: CountFollow[]; onOpen: (lines: CountFollow[]) => void }) {
  if (!lines.length) return null;
  const rows = groups(lines);
  return <>
    <Title>{state} ({lines.length} ชิ้น)</Title>
    <Table overflowMode="Popin" onRowClick={e => onOpen(rows[rowOf(e)])} headerRow={heads(HEADS)}>
      {rows.map((group, n) => {
        const [f] = group;
        return (
          <TableRow key={f.lineId} rowKey={f.lineId} data-n={n} interactive>
            <TableCell><Two small={group.map(x => x.tagNo ?? 'ไม่มีป้าย').join(', ')}>
              <Link onClick={() => onOpen(group)}>{f.name}{group.length > 1 && ` ${group.length} ชิ้น`}</Link>
            </Two></TableCell>
            <TableCell><ObjectStatus state={tone(f.result)}>{f.result}</ObjectStatus></TableCell>
            <TableCell>{f.who}</TableCell>
            <TableCell>{f.answer ? '-' : day(f.due)}</TableCell>
            <TableCell>{f.answer ? <ObjectStatus state="Positive">{f.answer}</ObjectStatus> : progress(f)}</TableCell>
          </TableRow>
        );
      })}
    </Table>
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
  if (f.why) return f.why;
  if (f.request) return `${f.request.requestNo} รออนุมัติ`;
  return f.notes[0]?.note ?? (f.files.length ? 'มีรูปแล้ว รอตรวจ' : 'ยังไม่มีใครเริ่มตาม');
}
