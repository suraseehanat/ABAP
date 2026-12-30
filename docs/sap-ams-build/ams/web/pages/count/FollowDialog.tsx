import { Button, Dialog, Input, Label, Option, Select, Title } from '@ui5/webcomponents-react';
import { useState } from 'react';
import { say } from '../../../shared/messages.ts';
import { COUNT_FILE, type CountFollow, type RoundView, type Spot, type User } from '../../../shared/types.ts';
import { api } from '../../api.ts';
import { go } from '../../router.ts';
import { Card, place, Strip, time, useAction } from '../../ui.tsx';
import { attach, confirmItem } from './evidence.ts';
import { PaperDialog } from './PaperDialog.tsx';
import { PickFile } from './parts.tsx';
import { WrongItem } from './WrongItem.tsx';

const NEXT: Record<string, string> = {
  'หาไม่เจอ': 'ถ้าเจอ ให้สแกนที่ของในหน้าตรวจนับ ถ้าอยู่นอกโรงงาน ขอรูปจากผู้ถือครองหรือใช้เอกสาร ถ้าค้นแล้วไม่พบ ให้ขอตัดออก',
  'ผิดที่': 'ถ้าจะใช้ที่ใหม่ต่อ ให้ขอย้ายที่ ถ้าไม่ ให้ยกกลับแล้วให้คนอื่นสแกนซ้ำ',
  'นอกทะเบียน': 'สืบก่อนว่าเป็นของใคร ถ้าเป็นของบริษัท แจ้งผู้ดูแลระบบ AMS ให้เพิ่มของชิ้นนี้ แล้วติดป้ายและสแกน'
    + ' ถ้าไม่ใช่ คืนเจ้าของแล้วแนบหลักฐาน',
};

/** Everything about one open matter: what was seen, what has been tried, and the ways to settle it. */
export function FollowDialog({ round, lines, user, onClose, onChange }: {
  round: RoundView; lines: CountFollow[]; user: User; onClose: () => void; onChange: () => Promise<void>;
}) {
  const [id, setId] = useState(lines[0].lineId);
  const [asking, setAsking] = useState<'paper' | 'wrong'>();
  const { error, run } = useAction();
  const fresh = lines.map(l => round.follow.find(f => f.lineId === l.lineId) ?? l);
  const f = fresh.find(l => l.lineId === id)!;
  const may = f.mine && !f.answer && round.status === 'ตามของ';
  const done = async () => { await onChange(); onClose(); };
  async function addNote(note: string) {
    for (const l of fresh) await api.post(`/lines/${l.lineId}/notes`, { note });
    await onChange();
  }
  return <>
    <Dialog open className="count-follow" headerText={`${f.name} ${f.result}`} onClose={onClose} footer={
      <div className="ask-buttons"><Button onClick={onClose}>ปิด</Button></div>}>
      <div className="count-ask">
        {error && <Strip design="Negative">{error}</Strip>}
        {f.answer ? <Strip design="Positive">{f.answer}</Strip>
          : <p>{f.why ?? (f.request ? 'รอหัวหน้าแผนกอนุมัติคำขอ' : NEXT[f.result])}</p>}
        {lines.length > 1 && <>
          <Label for="which">ชิ้นไหน</Label>
          <Select id="which" value={id} onChange={e => setId(e.detail.selectedOption.value!)}>
            {lines.map(l => <Option key={l.lineId} value={l.lineId}>{l.tagNo ?? l.name}</Option>)}
          </Select>
        </>}
        <Card rows={[
          ['เลขป้าย', f.tagNo ?? 'ไม่มีป้าย'],
          ['Serial number', f.serialNo ?? undefined],             // to compare with the photo
          ['ในรายการ', f.want ? place(f.want) : 'ไม่อยู่ในรายการ'],
          ['เจอที่', f.found.location ? place(f.found) : 'ไม่มีใครเห็น'],
          ['คนตาม', f.who],
          ['คำขอ', f.request ? `${f.request.requestNo} ${f.request.approved ? 'อนุมัติแล้ว' : 'รออนุมัติ'}` : undefined],
        ]} />
        {f.files.length > 0 && <div className="count-shots">{f.files.map(x => (
          <a key={x.fileId} href={`/api/files/${x.fileId}`} target="_blank" rel="noreferrer">
            {x.mime.startsWith('image/') && <img src={`/api/files/${x.fileId}`} alt="" />}{x.kind}
          </a>
        ))}</div>}
        {may && <Ways f={f} roundNo={round.roundNo} user={user} run={run} onAsk={setAsking} onDone={done} />}
        <Title>บันทึกการตาม</Title>
        {may && <NewNote pieces={lines.length} onNote={note => run(() => addNote(note))} />}
        {f.notes.map((n, i) => <p key={i}>{n.note}<br /><small>{n.by} {time(n.at)}</small></p>)}
        {!f.notes.length && <p>ยังไม่มีบันทึก</p>}
      </div>
    </Dialog>
    {asking === 'paper' && <PaperDialog roundNo={round.roundNo} itemId={f.itemId!} name={f.name} recountOf={f.lineId}
      onClose={() => setAsking(undefined)} onSaved={done} />}
    {asking === 'wrong' && <WrongItem f={f} roundNo={round.roundNo} onClose={() => setAsking(undefined)} onSaved={done} />}
  </>;
}

/** What can settle the matter, by its result and by who looks. */
function Ways({ f, roundNo, user, run, onAsk, onDone }: {
  f: CountFollow; roundNo: string; user: User; onAsk: (what: 'paper' | 'wrong') => void; onDone: () => Promise<void>;
  run: (action: () => Promise<unknown>) => Promise<boolean>;
}) {
  const keeps = (at: Spot | null) =>
    user.roles.some(r => r.role === 'ผู้ดูแลพื้นที่' && (!r.location || r.location === at?.location));
  const keeper = keeps(f.want);
  const { request } = f;
  /** One request at a time: the server would refuse a second one. */
  const ask = (type: string) => request
    ? <Button onClick={() => go(`/requests/${request.requestNo}`)}>ดูคำขอ {request.requestNo}</Button>
    : <Button onClick={() => go(`/requests/new?type=${encodeURIComponent(type)}&item=${f.itemId}`)}>ขอ{type}</Button>;
  const fromPhoto = () => run(() => confirmItem(roundNo, f.itemId!, { method: 'รูป', recountOf: f.lineId }).then(onDone));
  const returned = (file: File) => run(() => attach(f.lineId, COUNT_FILE.returned, file).then(onDone));
  const photos = f.files.filter(x => x.kind === COUNT_FILE.holder);
  return (
    <div className="count-ways">
      {f.result === 'หาไม่เจอ' && keeper && <>
        {photos.some(p => !p.mine) &&
          <Button design="Emphasized" onClick={fromPhoto}>รูปถูกต้อง บันทึกว่าเจอ</Button>}
        {photos.length > 0 && photos.every(p => p.mine) && <p>{say('own_photo')}</p>}
        <Button onClick={() => onAsk('paper')}>ยืนยันด้วยเอกสาร</Button>
        {ask('ตัดออก')}
      </>}
      {f.result === 'ผิดที่' && keeper && ask('ย้ายที่')}
      {f.itemId && f.found.location && keeps(f.found) && <Button onClick={() => onAsk('wrong')}>ไม่ใช่ชิ้นนี้</Button>}
      {f.result === 'นอกทะเบียน' && <PickFile onPick={returned}>แนบหลักฐานคืนเจ้าของ</PickFile>}
    </div>
  );
}
function NewNote({ pieces, onNote }: { pieces: number; onNote: (note: string) => Promise<boolean> }) {
  const [note, setNote] = useState('');
  return (
    <div className="typed">
      <Label for="note">ค้นที่ไหน ถามใคร ได้ความว่าอย่างไร{pieces > 1 && ` บันทึกให้ทั้ง ${pieces} ชิ้น`}</Label>
      <Input id="note" value={note} maxlength={200} onInput={e => setNote(e.target.value)} />
      <Button disabled={!note.trim()} onClick={async () => { if (await onNote(note)) setNote(''); }}>บันทึก</Button>
    </div>
  );
}
