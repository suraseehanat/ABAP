import type { CountThing, RoundView } from '../../../shared/types.ts';
import { place, time } from '../../ui.tsx';
import { joined } from './parts.tsx';
import { resultOf, seenAt } from './RoundItems.tsx';
import { RESULTS } from './RoundSummary.tsx';

/** The paper of the round, for the file of the auditor. Only the printer sees it (count.css), so it uses plain tables. */
export const RoundReport = ({ round: r, things }: { round: RoundView; things: CountThing[] }) => (
  <div className="count-report">
    <h1>ผลตรวจนับ {r.roundNo}</h1>
    <p>{joined([
      `โรงงาน ${r.plant} ${r.plantName}`, r.status, `ล็อกรายการ ${time(r.lockedAt)}`, r.closedAt && `ปิดรอบ ${time(r.closedAt)}`,
    ])}</p>
    <Paper heads={['พื้นที่', 'คนนับ', 'ต้องนับ', ...RESULTS, 'หัวหน้าแผนก']} rows={[
      ...r.areas.map(a => [
        `${a.location} ${a.name}`, a.counterNames.join(', '), a.expected, ...RESULTS.map(k => a.totals[k]),
        a.signedBy ? `${a.signedBy} ${time(a.signedAt)}` : 'ยังไม่เซ็น',
      ]),
      ['รวม', '', r.expected, ...RESULTS.map(k => r.totals[k]), ''],
    ]} />
    {r.follow.length > 0 && <h2>ของที่ผลไม่ตรง</h2>}
    {r.follow.length > 0 && <Paper heads={['ของ', 'เลขป้าย', 'ผล', 'คนตาม', 'คำตอบ']}
      rows={r.follow.map(f => [f.name, f.tagNo, f.result, f.who, f.answer ?? 'ยังไม่มีคำตอบ'])} />}
    <h2>ผลรายชิ้น</h2>
    <Paper heads={['ของ', 'เลขป้าย', 'ในรายการ', 'ผล', 'เจอที่', 'สภาพ', 'ใครนับ เมื่อไร']} rows={things.map(t => {
      const [last] = t.lines;
      const who = last && `${last.countedBy} ${time(last.countedAt)}`;
      return [t.name, t.tagNo, t.want && place(t.want), resultOf(t), seenAt(t), last?.condition, who];
    })} />
  </div>
);
type Cell = string | number | null | undefined;
const Paper = ({ heads, rows }: { heads: string[]; rows: Cell[][] }) => (
  <table>
    <thead><tr>{heads.map(h => <th key={h}>{h}</th>)}</tr></thead>
    <tbody>{rows.map((row, n) => <tr key={n}>{row.map((cell, i) => <td key={i}>{cell ?? '-'}</td>)}</tr>)}</tbody>
  </table>
);
