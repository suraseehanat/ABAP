// Numbers and first labels, at a PC with a label printer: reserve, choose, look at the preview, print.
import './labels.css';
import {
  Button, Input, Label, MessageStrip, Option, SegmentedButton, SegmentedButtonItem, Select, Text, Title,
} from '@ui5/webcomponents-react';
import { useState } from 'react';
import type { TagRow } from '../../../shared/types.ts';
import { api } from '../../api.ts';
import type { PageProps } from '../../pages.ts';
import { Page, useAction, useLoad, Waiting } from '../../ui.tsx';
import { GoLink } from '../items/GoLink.tsx';
import { CloseDialog, ReserveDialog } from './dialogs.tsx';
import { Sheet, sheetReady, type Paper } from './Sheet.tsx';
import { TagTable } from './TagTable.tsx';

const STATES = [['free', 'ยังไม่พิมพ์'], ['printed', 'พิมพ์แล้ว'], ['all', 'ทั้งหมด']];

export function PrintPage({ user }: PageProps) {
  const [state, setState] = useState('free');
  const [q, setQ] = useState('');
  const [chosen, setChosen] = useState<TagRow[]>([]);
  const [paper, setPaper] = useState<Paper>('roll');
  const [note, setNote] = useState('');
  const [dialog, setDialog] = useState<'reserve' | TagRow | null>(null);
  const { data, error, again } = useLoad(
    () => api.get<{ labels: TagRow[]; total: number }>(`/labels?state=${state}&q=${encodeURIComponent(q)}`), [state, q]);
  const action = useAction();
  const mayPrint = user.roles.some(r => r.role === 'ผู้ดูแลพื้นที่');

  const done = (text: string) => { setDialog(null); setNote(text); again(); };
  const print = () => action.run(async () => {
    await sheetReady();
    const first = chosen.filter(l => l.print === 'first').map(l => l.tagNo);
    if (first.length) await api.post('/labels/print', { tags: first, reason: 'ใบแรก' });
    setChosen(chosen.map(l => ({ ...l, print: 'again' })));
    setNote('จดการพิมพ์แล้ว ถ้ากระดาษไม่ออก กดพิมพ์อีกครั้งได้ภายในวันนี้ ยังนับเป็นใบเดิม');
    window.print();
    again();
  });

  return (
    <Page wide busy={action.busy} error={action.error || (data && error)} footer={mayPrint && <>
      <Select value={paper} onChange={e => setPaper(e.target.value as Paper)} accessibleName="กระดาษ">
        <Option value="roll">ม้วนป้าย 50 × 25 มม.</Option>
        <Option value="a4">กระดาษ A4 แผ่นละ 44 ใบ</Option>
      </Select>
      <Button design="Emphasized" icon="print" disabled={!chosen.length || action.busy} onClick={print}>
        {chosen.length ? `พิมพ์ ${chosen.length} ใบ` : 'พิมพ์'}
      </Button>
    </>}>
      {note && <MessageStrip design="Positive" onClose={() => setNote('')}>{note}</MessageStrip>}
      <div className="tag-bar">
        <SegmentedButton accessibleName="แสดงป้าย" onSelectionChange={e => setState(e.detail.selectedItems[0].dataset.state!)}>
          {STATES.map(([key, text]) =>
            <SegmentedButtonItem key={key} data-state={key} selected={key === state}>{text}</SegmentedButtonItem>)}
        </SegmentedButton>
        <Input type="Search" showClearIcon accessibleName="ค้นหาป้าย" placeholder="ค้นเลขป้าย ชื่อ หรือ serial"
          value={q} onChange={e => setQ(e.target.value)} />
        <Button onClick={() => setDialog('reserve')}>จองเลขใหม่</Button>
      </div>
      {mayPrint && state !== 'free' && <Text>
        ป้ายที่พิมพ์ก่อนวันนี้เลือกไม่ได้ ถ้าไหม้หรือหลุด ใช้<GoLink to="/labels/reprint">พิมพ์ป้ายแทน</GoLink>
      </Text>}
      {!data ? <Waiting error={error} again={again} /> : (
        <div className="tag-choose">
          <TagTable labels={data.labels} chosen={mayPrint ? chosen : null} onChoose={setChosen} onClose={setDialog} />
          {mayPrint && (
            <aside className="card">
              <Title>ตัวอย่างก่อนพิมพ์</Title>
              {chosen.length ? <Sheet labels={chosen} paper={paper} /> : <Label>เลือกป้ายจากรายการ</Label>}
            </aside>
          )}
        </div>
      )}
      {data && data.total > data.labels.length &&
        <Label>แสดง {data.labels.length} จาก {data.total} เลข ใช้ช่องค้นเพื่อหาเลขอื่น</Label>}
      {dialog === 'reserve' &&
        <ReserveDialog onClose={() => setDialog(null)} onDone={text => { setState('free'); done(text); }} />}
      {dialog && dialog !== 'reserve' && <CloseDialog label={dialog} onClose={() => setDialog(null)} onDone={done} />}
    </Page>
  );
}
