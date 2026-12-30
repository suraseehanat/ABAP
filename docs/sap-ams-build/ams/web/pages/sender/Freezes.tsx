// The times without sending: what is open now, what is planned, and how the last one ended. Only the administrator acts.
import { Button, CheckBox, DateTimePicker, Label, Option, Select, Title } from '@ui5/webcomponents-react';
import { useState } from 'react';
import { FREEZE_REASONS, type Freeze } from '../../../shared/types.ts';
import { api } from '../../api.ts';
import { Strip, time } from '../../ui.tsx';
import { Ask } from './Ask.tsx';

export function Freezes({ freezes, admin, onChange }: { freezes: Freeze[]; admin: boolean; onChange: () => void }) {
  const [adding, setAdding] = useState(false);
  const [releasing, setReleasing] = useState<Freeze | null>(null);
  const done = () => { setAdding(false); setReleasing(null); onChange(); };
  const open = freezes.filter(f => !f.releasedAt), last = freezes.find(f => f.releasedAt);
  return (
    <section className="card queue">
      <div className="queue-bar">
        <Title level="H5">ช่วงงดส่ง</Title>
        {admin && <Button onClick={() => setAdding(true)}>เพิ่มช่วงงดส่ง</Button>}
      </div>
      {open.map(f => (
        <div key={f.freezeId} className="queue-freeze">
          <Strip design={f.active ? 'Critical' : 'Information'}>
            company code {f.companyCode} {f.active ? 'งดส่งตั้งแต่' : 'จะงดส่งตั้งแต่'} {time(f.startsAt)} เพราะ {f.reason}
            {f.active && ' รายการที่รอจะส่งเองหลังปลด'}
          </Strip>
          {admin && <Button onClick={() => setReleasing(f)}>ปลดงดส่ง</Button>}
        </div>
      ))}
      {!open.length && <p>ตอนนี้ส่งได้ตามปกติ ทุก 15 นาที</p>}
      {last && <small>
        ครั้งล่าสุด {last.reason} ตั้งแต่ {time(last.startsAt)} ปลดเมื่อ {time(last.releasedAt)} โดย{last.releasedBy}
      </small>}
      {adding && <AddFreeze onClose={() => setAdding(false)} onDone={done} />}
      {releasing && <ReleaseFreeze freeze={releasing} onClose={() => setReleasing(null)} onDone={done} />}
    </section>
  );
}

type Dialog = { onClose: () => void; onDone: () => void };
function AddFreeze({ onClose, onDone }: Dialog) {
  const [reason, setReason] = useState<string>(FREEZE_REASONS[0]);
  const [from, setFrom] = useState('');
  const save = () => api.post('/freezes', { reason, startsAt: from ? `${from}:00+07:00` : null }).then(onDone);
  return (
    <Ask title="เพิ่มช่วงงดส่ง" ok="งดส่ง" onOk={save} onClose={onClose}>
      <Label for="reason">เหตุผล</Label>
      <Select id="reason" onChange={e => setReason(e.detail.selectedOption.textContent!)}>
        {FREEZE_REASONS.map(r => <Option key={r} selected={r === reason}>{r}</Option>)}
      </Select>
      <Label for="starts">เริ่มเมื่อ ถ้าเว้นว่างคือเริ่มเดี๋ยวนี้</Label>
      <DateTimePicker id="starts" value={from} valueFormat="yyyy-MM-dd'T'HH:mm" displayFormat="dd.MM.yyyy HH:mm"
        primaryCalendarType="Gregorian" placeholder="14.01.2027 18:00"
        onChange={e => setFrom(e.detail.value)} />
      <p>คนหน้างานยังย้ายและรับของได้ตามปกติ ช่วงนี้จบเมื่อมีคนกดปลดเท่านั้น</p>
    </Ask>
  );
}
/** The end of a year is the only moment at which AMS learns that a year is closed. */
function ReleaseFreeze({ freeze: f, onClose, onDone }: Dialog & { freeze: Freeze }) {
  const [closed, setClosed] = useState(false);
  const save = () => api.post(`/freezes/${f.freezeId}/release`, closed ? { closedYear: f.closes } : {}).then(onDone);
  return (
    <Ask title="ปลดงดส่ง" ok="ปลดงดส่ง" onOk={save} onClose={onClose}>
      <p>ปลดเมื่อเรื่อง {f.reason} จบแล้ว รายการที่รออยู่จะส่งในรอบถัดไป</p>
      {f.closes && <CheckBox text={`บัญชีปิดปี ${f.closes} แล้ว`} checked={closed} onChange={e => setClosed(e.target.checked)} />}
      {f.closes && <p>ถ้าปิดปีแล้ว การย้ายที่มีผลในปี {f.closes} จะไม่ถูกส่ง บัญชีต้องเลือกวันที่ใหม่</p>}
    </Ask>
  );
}
