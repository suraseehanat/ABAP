// Accounting has posted the retirement in SAP and enters the document number, then the item is closed in AMS as well.
import { Button, DatePicker, Input, Label, Text, Title } from '@ui5/webcomponents-react';
import { useState } from 'react';
import type { RequestView } from '../../../shared/types.ts';

type Posting = { sapDocNo: string; fiscalYear: number; effectiveOn: string };

export function PostForm({ request: r, busy, onPost }: { request: RequestView; busy: boolean; onPost: (p: Posting) => void }) {
  const [sapDocNo, setDoc] = useState('');
  const [effectiveOn, setDay] = useState(r.today);
  const inSap = r.numbers.length > 0;
  // the fiscal year of the sample company is the calendar year
  const post = () => onPost({ sapDocNo, effectiveOn, fiscalYear: Number(effectiveOn.slice(0, 4)) });
  return (
    <form className="card asking" onSubmit={e => { e.preventDefault(); post(); }}>
      <Title level="H5">{inSap ? 'ลงบัญชีตัดออกใน SAP แล้ว' : 'ปิดคำขอ'}</Title>
      {inSap
        ? <><Label for="doc" required>เลขเอกสาร SAP</Label>
          <Input id="doc" value={sapDocNo} maxlength={10} placeholder="100000289"
            onInput={e => setDoc(e.target.value.trim())} /></>
        : <Text>ของนี้ไม่มีเลข SAP จึงไม่ต้องใส่เลขเอกสาร</Text>}
      <Label for="off" required>วันที่ของพ้นมือ ตรงกับ Asset Value Date</Label>
      <DatePicker id="off" value={effectiveOn} maxDate={r.today} valueFormat="yyyy-MM-dd" displayFormat="dd.MM.yyyy"
        primaryCalendarType="Gregorian" onChange={e => setDay(e.detail.value)} />
      <Button type="Submit" design="Emphasized" disabled={busy || (inSap && !sapDocNo) || !effectiveOn}>
        {busy ? 'กำลังบันทึก' : 'บันทึกและปิดคำขอ'}
      </Button>
    </form>
  );
}
