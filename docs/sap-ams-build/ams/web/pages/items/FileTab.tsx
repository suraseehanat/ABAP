// Photos and documents of one item, and the button that adds one more, straight from the camera of the phone.
import '@ui5/webcomponents-icons/dist/camera.js';
import { Button, DatePicker, FileUploader, Input, Label, Option, Select } from '@ui5/webcomponents-react';
import { useState } from 'react';
import type { ItemFile, ItemPage } from '../../../shared/types.ts';
import { api, ApiError } from '../../api.ts';
import { sendPhoto, shrink } from '../../photo.ts';
import { Card, day, Empty, Strip, useAction, useLoad, Waiting } from '../../ui.tsx';

const PHOTOS = ['รูปทั้งเครื่อง', 'รูปป้าย'];
const PAPERS = ['ใบรับมอบ', 'ใบกำกับภาษี', 'เล่มทะเบียนรถ', 'ใบรับซาก'];

export function FileTab({ item, onAdded }: { item: ItemPage; onAdded: () => void }) {
  const { data, error, again } = useLoad(() => api.get<ItemFile[]>(`/items/${item.itemId}/files`));
  return (
    <>
      {item.may.attach && <AddFile itemId={item.itemId} onAdded={() => { again(); onAdded(); }} />}
      {error && <Strip design="Negative">{error}</Strip>}
      {!data && !error && <Waiting />}
      {data?.length === 0 && <Empty title="ยังไม่มีรูปหรือเอกสาร"
        hint={item.may.attach ? 'ถ่ายรูปป้ายกับรูปทั้งเครื่องไว้ คนนับรอบหน้าจะหาเจอ' : undefined} />}
      <div className="item-files">{data?.map(f => <File key={f.fileId} file={f} />)}</div>
    </>
  );
}
const File = ({ file: f }: { file: ItemFile }) => (
  <a className="card" href={`/api/files/${f.fileId}`} target="_blank">
    {f.mime === 'application/pdf' ? <span className="paper">PDF</span>
      : <img src={`/api/files/${f.fileId}`} alt={f.kind} loading="lazy" />}
    <b>{f.kind}</b>
    {f.docNo && <span>เลขที่ {f.docNo}</span>}
    <small>{f.docDate ? `ลงวันที่ ${day(f.docDate)}` : `วันที่ ${day(f.takenOn)}`} โดย {f.addedBy}</small>
  </a>
);

function AddFile({ itemId, onAdded }: { itemId: string; onAdded: () => void }) {
  const [kind, setKind] = useState(PHOTOS[0]);
  const [doc, setDoc] = useState({ doc_no: '', doc_date: '' });
  const [file, setFile] = useState<globalThis.File>();  // kept until it has arrived: a lost network must not cost the photo
  const { busy, error, run } = useAction();
  const send = (picked: globalThis.File) => run(async () => {
    setFile(picked);
    const about = new URLSearchParams({ kind, ...(PAPERS.includes(kind) ? doc : {}) });
    const small = picked.type === 'application/pdf' ? picked
      : await shrink(picked).catch(() => { throw new ApiError('bad_file'); });       // not a picture after all
    await sendPhoto(`/items/${itemId}/files?${about}`, small);
    setFile(undefined);
    onAdded();
  });
  return (
    <Card title="เพิ่มรูปหรือเอกสาร">
      <div className="item-fields">
        {error && <Strip design="Negative">{error}</Strip>}
        <Label for="kind">ชนิด</Label>
        <Select id="kind" onChange={e => setKind(e.detail.selectedOption.textContent!)}>
          {[...PHOTOS, ...PAPERS].map(k => <Option key={k} selected={k === kind}>{k}</Option>)}
        </Select>
        {PAPERS.includes(kind) && <>
          <Label for="docNo">เลขที่บนเอกสาร</Label>
          <Input id="docNo" value={doc.doc_no} maxlength={40} onInput={e => setDoc({ ...doc, doc_no: e.target.value })} />
          <Label for="docDate">วันที่บนเอกสาร</Label>
          <DatePicker id="docDate" value={doc.doc_date} valueFormat="yyyy-MM-dd" displayFormat="dd.MM.yyyy"
            primaryCalendarType="Gregorian" onChange={e => setDoc({ ...doc, doc_date: e.detail.value })} />
        </>}
        <FileUploader hideInput accept="image/*,application/pdf" disabled={busy}
          onChange={e => e.detail.files?.[0] && send(e.detail.files[0])}>
          <Button icon="camera" design="Emphasized" disabled={busy}>{busy ? 'กำลังส่ง' : 'ถ่ายรูปหรือเลือกไฟล์'}</Button>
        </FileUploader>
        {error && file && <Button disabled={busy} onClick={() => send(file)}>ส่งไฟล์เดิมอีกครั้ง</Button>}
      </div>
    </Card>
  );
}
