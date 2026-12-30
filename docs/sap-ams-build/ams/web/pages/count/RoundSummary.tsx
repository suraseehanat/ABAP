import { Button, Dialog, Table, TableCell, TableRow, Title } from '@ui5/webcomponents-react';
import { useState } from 'react';
import type { CountResult, RoundArea, RoundView, User } from '../../../shared/types.ts';
import { api } from '../../api.ts';
import { Strip, time, useAction } from '../../ui.tsx';
import { heads, Two, type Head } from './cells.tsx';
import { FollowTable } from './FollowTable.tsx';
import { joined } from './parts.tsx';

export const RESULTS: CountResult[] = ['ตรง', 'ผิดที่', 'หาไม่เจอ', 'นอกทะเบียน'];
const NUMBERS = ['ต้องนับ', ...RESULTS].map((name): Head => [name, '6rem', undefined, true]);
const HEADS: Head[] = [['พื้นที่', '13rem', '22%'], ...NUMBERS, ['การนับและลายเซ็น', '15rem', '30%']];

/** The result of each area with its signature, and below it everything that still needs an answer. */
export function RoundSummary({ round, user, onChange }: { round: RoundView; user: User; onChange: () => Promise<void> }) {
  const { busy, error, run } = useAction();
  const [standIn, setStandIn] = useState<RoundArea>();
  const accounting = user.roles.some(r => r.role === 'บัญชีสินทรัพย์');
  const number = (n: number) => round.lockedAt ? n : '-';                // nothing is known before the list is locked
  const act = (a: RoundArea, step: 'finish' | 'sign') => run(async () => {
    await api.post(`/rounds/${round.roundNo}/areas/${a.location}/${step}`);
    setStandIn(undefined);
    await onChange();
  });
  return (
    <div className="count-summary">
      {error && <Strip design="Negative">{error}</Strip>}
      <Title level="H4">ผลตามพื้นที่</Title>
      <Table overflowMode="Popin" headerRow={heads(HEADS)}>
        {round.areas.map(a => (
          <TableRow key={a.location} rowKey={a.location}>
            <TableCell><Two small={a.counterNames.join(', ')}><b>{a.location} {a.name}</b></Two></TableCell>
            <TableCell>{number(a.expected)}</TableCell>
            {RESULTS.map(r => <TableCell key={r}>{number(a.totals[r])}</TableCell>)}
            <TableCell><Two>
              <span>{stateOf(a, round)}</span>
              {accounting && a.atWork.length > 0 &&
                <Button design="Transparent" onClick={() => setStandIn(a)}>จบพื้นที่แทนคนนับ</Button>}
              {a.maySign && round.status === 'ตามของ' && !a.signedBy &&
                <Button disabled={busy} onClick={() => act(a, 'sign')}>เซ็นรับผล {a.location}</Button>}
            </Two></TableCell>
          </TableRow>
        ))}
        <TableRow rowKey="sum">
          <TableCell><b>รวม</b></TableCell>
          <TableCell><b>{number(round.expected)}</b></TableCell>
          {RESULTS.map(r => <TableCell key={r}><b>{number(round.totals[r])}</b></TableCell>)}
          <TableCell />
        </TableRow>
      </Table>
      {round.follow.length > 0 && <FollowTable round={round} user={user} onChange={onChange} />}
      {standIn && <StandIn area={standIn} busy={busy}
        onClose={() => setStandIn(undefined)} onEnd={() => act(standIn, 'finish')} />}
    </div>
  );
}
function stateOf(a: RoundArea, round: RoundView) {
  if (a.signedBy) return `${a.signedBy} เซ็นเมื่อ ${time(a.signedAt)}`;
  if (round.status === 'ตามของ') return `รอ${a.head ?? 'หัวหน้าแผนก'}เซ็น`;
  if (a.finishedAt) return `จบเมื่อ ${time(a.finishedAt)}`;
  if (round.status === 'เตรียม') return 'ยังไม่เริ่ม';
  const left = a.expected - a.counted;
  const state = left ? `เหลือ ${left} ชิ้น` : a.expected ? 'ครบแล้ว รอคนนับกดจบ' : 'ไม่มีของในรายการ';
  return joined([state, ...a.atWork.map(p => p.waiting ? `${p.name} ยังไม่ได้ส่ง ${p.waiting} รายการ` : `${p.name} กำลังนับ`)]);
}

/** A phone that is lost can never say that it is done, so accounting may end the area. */
const StandIn = ({ area, busy, onClose, onEnd }: { area: RoundArea; busy: boolean; onClose: () => void; onEnd: () => void }) => (
  <Dialog open headerText={`จบพื้นที่ ${area.location} แทนคนนับ`} onClose={onClose} footer={
    <div className="count-buttons">
      <Button onClick={onClose}>กลับ</Button>
      <Button design="Emphasized" disabled={busy} onClick={onEnd}>จบพื้นที่</Button>
    </div>}>
    <div className="count-ask">
      <p>ใช้เมื่อโทรศัพท์ของคนนับหายหรือเสีย ชื่อคุณจะเป็นคนจบพื้นที่นี้</p>
      {area.atWork.map((p, n) => <p key={n}>{p.name} ค้าง {p.waiting} รายการ ติดต่อล่าสุด {time(p.heardAt)}</p>)}
      <p>ถ้ารายการที่ค้างส่งมาทีหลัง ระบบยังนับให้จนกว่าจะปิดรอบ</p>
    </div>
  </Dialog>
);
