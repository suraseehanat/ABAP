import { Button, Label, ObjectStatus, Option, Select, Table, TableCell, TableRow } from '@ui5/webcomponents-react';
import { useState } from 'react';
import type { CountLine, CountThing, RoundView, User } from '../../../shared/types.ts';
import { place, time, tone, useLoad, Waiting } from '../../ui.tsx';
import { heads, Two, type Head } from './cells.tsx';
import { PaperDialog } from './PaperDialog.tsx';
import { joined } from './parts.tsx';
import { RESULTS } from './RoundSummary.tsx';

const HEADS: Head[] = [
  ['ของ', '15rem', '26%'], ['อยู่ในรายการที่', '8rem'], ['ผล', '8rem'],
  ['เจอที่', '8rem'], ['สภาพ', '7rem'], ['ใครนับ เมื่อไร', '14rem', '26%'],
];
const ALL = 'ทั้งหมด', NOT_YET = 'ยังไม่นับ', AWAY = ['ส่งซ่อม', 'ให้ยืม', 'รอตัดออก'];
export const resultOf = (t: CountThing) => t.lines[0]?.result ?? NOT_YET;
/** Where it was seen, or what stands in for that. */
export function seenAt({ lines: [last], photos }: CountThing) {
  if (!last?.method) return '-';
  return joined([last.location ? place(last) : `ยืนยันด้วย${last.method}`, last.method === 'รูป' && !photos && 'ยังไม่มีรูป']);
}

/** Every item of the list and every find, with its newest line. Older lines stay readable below it. */
export function RoundItems({ round, user, things: { data: things, error, again }, onChange }: {
  round: RoundView; user: User; things: ReturnType<typeof useLoad<CountThing[]>>; onChange: () => Promise<void>;
}) {
  const [only, setOnly] = useState(ALL);
  const [paper, setPaper] = useState<CountThing>();
  if (!things) return <Waiting error={error} again={again} />;
  const shown = things.filter(t => only === ALL || resultOf(t) === only);
  const areas = user.roles.filter(r => r.role === 'ผู้ดูแลพื้นที่').map(r => r.location);
  const keeps = (t: CountThing) => areas.includes(null) || areas.includes(t.want?.location ?? '');
  // an item that is out of the house cannot be scanned: its keeper has a paper instead
  const needsPaper = (t: CountThing) => !t.lines.length && AWAY.includes(t.itemStatus!) && keeps(t) && !round.closedAt;
  const none = round.lockedAt ? 'ไม่มีชิ้นที่ได้ผลนี้' : 'รายการจะขึ้นเมื่อกดเริ่มนับ';
  return (
    <div className="count-summary">
      <div className="count-only">
        <Label for="only">แสดงเฉพาะ</Label>
        <Select id="only" value={only} onChange={e => setOnly(e.detail.selectedOption.value!)}>
          {[ALL, ...RESULTS, NOT_YET].map(r => <Option key={r} value={r}>{r}</Option>)}
        </Select>
        <span>{shown.length} ชิ้น</span>
      </div>
      <Table overflowMode="Popin" noDataText={none} headerRow={heads(HEADS)}>
        {shown.map(t => <TableRow key={t.itemId ?? t.lines[0].lineId} rowKey={t.itemId ?? t.lines[0].lineId}>
          <TableCell><Two small={joined([t.tagNo ?? 'ไม่มีป้าย', t.itemStatus !== 'พร้อมใช้' && t.itemStatus])}>
            <b>{t.name}</b>
          </Two></TableCell>
          <TableCell>{t.want ? place(t.want) : 'ไม่อยู่ในรายการ'}</TableCell>
          <TableCell>{needsPaper(t) ? <Button onClick={() => setPaper(t)}>ยืนยันด้วยเอกสาร</Button>
            : <ObjectStatus state={tone(resultOf(t))}>{resultOf(t)}</ObjectStatus>}</TableCell>
          <TableCell>{seenAt(t)}</TableCell>
          <TableCell>{t.lines[0]?.condition ?? '-'}</TableCell>
          <TableCell><Lines of={t} /></TableCell>
        </TableRow>)}
      </Table>
      {paper && <PaperDialog roundNo={round.roundNo} itemId={paper.itemId!} name={paper.name}
        onClose={() => setPaper(undefined)} onSaved={onChange} />}
    </div>
  );
}
function Lines({ of: { lines: [last, ...older] } }: { of: CountThing }) {
  const who = (l: CountLine) => `${l.countedBy} ${time(l.countedAt)}`;
  if (!last) return '-';
  return (
    <Two>
      <span>{who(last)}</span>
      {older.map(l => <small key={l.lineId}>ก่อนหน้านี้ {l.result} {l.location && place(l)} {who(l)}</small>)}
    </Two>
  );
}
