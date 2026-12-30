// Accounting enters the depreciation of the run for each asset class. The sum shows whether a figure was typed wrong.
import { Button, Dialog, Input, Label } from '@ui5/webcomponents-react';
import { useState } from 'react';
import type { PeriodKey } from '../../../shared/types.ts';
import { api } from '../../api.ts';
import { money, Strip, useAction } from '../../ui.tsx';
import { className, periodName } from './words.ts';

const AMOUNT = /^-?\d{1,15}(\.\d{1,2})?$/;
const plain = (typed: string) => typed.replace(/[,\s]/g, '');                 // 150,000.00 is how a report shows it

export function ConfirmDialog({ period, amounts, classes, onClose, onDone }: {
  period: PeriodKey; amounts: Record<string, string>; classes: string[]; onClose: () => void; onDone: (p: PeriodKey) => void;
}) {
  const all = [...new Set([...classes, ...Object.keys(amounts)])].sort();
  const [typed, setTyped] = useState(amounts);
  const { busy, error, run } = useAction();
  const values = all.map(c => plain(typed[c] ?? '')), good = values.every(v => AMOUNT.test(v));
  const total = values.reduce((sum, v) => sum + (AMOUNT.test(v) ? Math.round(Number(v) * 100) : 0), 0) / 100;
  const save = () => run(async () => {
    await api.post('/periods', { ...period, amounts: Object.fromEntries(all.map((c, i) => [c, values[i]])) });
    onDone(period);
  });
  return (
    <Dialog open headerText={`ยืนยันงวด ${periodName(period)}`} onClose={onClose} footer={
      <div className="sync-buttons">
        <Button onClick={onClose}>ยกเลิก</Button>
        <Button design="Emphasized" disabled={busy || !good} onClick={save}>
          {busy ? 'กำลังบันทึก' : 'ยืนยันและอ่านจาก SAP'}
        </Button>
      </div>}>
      <div className="sync-amounts">
        {error && <Strip design="Negative">{error}</Strip>}
        <p className="sync-text">ใส่ค่าเสื่อมตามผลรัน AFAB ที่ตรวจแล้ว กลุ่มที่ไม่มีใส่&nbsp;0</p>
        {all.map((c, i) => (
          <div key={c} className="sync-amount">
            <Label for={`class-${c}`}>{className(c)}</Label>
            <Input id={`class-${c}`} value={typed[c] ?? ''} placeholder="0.00"
              valueState={values[i] && !AMOUNT.test(values[i]) ? 'Negative' : 'None'}
              valueStateMessage={<div>ใส่เป็นตัวเลข ทศนิยมไม่เกินสองตำแหน่ง</div>}
              onInput={e => { const { value } = e.target; setTyped(t => ({ ...t, [c]: value })); }} />
          </div>
        ))}
        <div className="sync-amount"><b>รวม</b><b className="sync-sum">{money(String(total))}</b></div>
      </div>
    </Dialog>
  );
}
