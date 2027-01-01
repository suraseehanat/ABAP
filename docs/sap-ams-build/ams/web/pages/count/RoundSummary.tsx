import { Button, Dialog, Table, TableCell, TableRow, Title } from '@ui5/webcomponents-react';
import { useState } from 'react';
import type { CountResult, RoundArea, RoundView, User } from '../../../shared/types.ts';
import { api } from '../../api.ts';
import { time, type useAction } from '../../ui.tsx';
import { heads, Two, type Head } from './cells.tsx';
import { CountersDialog } from './CountersDialog.tsx';
import { FollowTable, waitsFor } from './FollowTable.tsx';
import { joined } from './parts.tsx';

export const RESULTS: CountResult[] = ['ตรง', 'ผิดที่', 'หาไม่เจอ', 'นอกทะเบียน'];
const NUMBERS = ['ต้องนับ', ...RESULTS].map((name): Head => [name, '6rem', undefined, true]);
const HEADS: Head[] = [['พื้นที่', '13rem', '22%'], ...NUMBERS, ['การนับและลายเซ็น', '15rem', '30%']];

/** The result of each area with its signature, and everything that still needs an answer. That stands on top for whoever has
 *  something to follow; a head comes to sign. step: the page shows what went wrong. */
export function RoundSummary({ round, user, step: { busy, run }, onChange }: {
  round: RoundView; user: User; step: ReturnType<typeof useAction>; onChange: () => Promise<void>;
}) {
  const [standIn, setStandIn] = useState<RoundArea>();
  const [staff, setStaff] = useState<RoundArea>();    // its counters are being changed
  const accounting = user.roles.some(r => r.role === 'บัญชีสินทรัพย์');
  const number = (n: number) => round.lockedAt ? n : '-';                // nothing is known before the list is locked
  const act = (a: RoundArea, step: 'finish' | 'sign') => run(async () => {
    setStandIn(undefined);                            // or the dialog would cover the message
    await api.post(`/rounds/${round.roundNo}/areas/${a.location}/${step}`);
    await onChange();
  });
  const follow = round.follow.length > 0 && <FollowTable round={round} user={user} onChange={onChange} />;
  const followFirst = round.status === 'ตามของ' && round.follow.some(f => waitsFor(user, f));
  return (
    <div className="count-summary">
      {followFirst && follow}
      <Title>ผลตามพื้นที่</Title>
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
              {accounting && round.status === 'กำลังนับ' && !a.finishedAt &&
                <Button design="Transparent" onClick={() => setStaff(a)}>เปลี่ยนคนนับ</Button>}
              {a.maySign && round.status === 'ตามของ' && !a.signedBy && !openIn(a, round) &&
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
      {!followFirst && follow}
      {standIn && <StandIn area={standIn} busy={busy}
        onClose={() => setStandIn(undefined)} onEnd={() => act(standIn, 'finish')} />}
      {staff && <CountersDialog round={round} area={staff}
        onClose={() => setStaff(undefined)} onSaved={onChange} />}
    </div>
  );
}
/** Things of an area without an answer. The head signs when none is left. */
const openIn = (a: RoundArea, round: RoundView) =>
  round.follow.filter(f => !f.answer && (f.want ?? f.found).location === a.location).length;
function stateOf(a: RoundArea, round: RoundView) {
  if (a.signedBy) return `${a.signedBy} เซ็นเมื่อ ${time(a.signedAt)}`;
  const open = openIn(a, round);
  if (round.status === 'ตามของ') return open ? `เซ็นได้เมื่อตามครบ เหลือ ${open} ชิ้น` : `รอ${a.head ?? 'หัวหน้าแผนก'}เซ็น`;
  if (a.finishedAt) return `จบเมื่อ ${time(a.finishedAt)}`;
  if (round.status === 'เตรียม') return 'ยังไม่เริ่ม';
  const left = a.expected - a.counted;
  const pressed = a.atWork.length > 0 && a.atWork.every(p => p.pressed);
  const state = left ? `เหลือ ${left} ชิ้น` : !a.expected ? 'ไม่มีของในรายการ'
    : pressed ? 'ครบแล้ว รอโทรศัพท์ส่งให้ครบ' : 'ครบแล้ว รอคนนับกดจบ';
  return joined([state, ...a.atWork.map(p => {
    const phones = p.phones > 1 ? ` (${p.phones} เครื่อง)` : '';
    return (p.waiting ? `${p.name} ยังไม่ได้ส่ง ${p.waiting} รายการ` : `${p.name} กำลังนับ`) + phones;
  })]);
}

/** A phone that is lost can never say that it is done, so accounting may end the area. */
const StandIn = ({ area, busy, onClose, onEnd }: { area: RoundArea; busy: boolean; onClose: () => void; onEnd: () => void }) => (
  <Dialog open headerText={`จบพื้นที่ ${area.location} แทนคนนับ`} onClose={onClose} footer={
    <div className="ask-buttons">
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
