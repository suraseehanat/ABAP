// One message: what was sent, what SAP said to it, what SAP has now, who made it, and what the administrator can do.
import { Button, ObjectStatus, Text, Title } from '@ui5/webcomponents-react';
import { useState } from 'react';
import { codeOf, meaningOf } from '../../../shared/sap-messages.ts';
import type { OutboxMessage } from '../../../shared/types.ts';
import { api } from '../../api.ts';
import type { PageProps } from '../../pages.ts';
import { assetNo, Back, Card, day, Page, Strip, time, tone, useAction, useLoad, Waiting } from '../../ui.tsx';
import { GoLink } from '../items/GoLink.tsx';
import { thai } from '../sync/words.ts';
import { AnewDialog, CancelDialog } from './MessageDialogs.tsx';
import { ValueTable } from './ValueTable.tsx';
import { answer, fullText, subject } from './words.ts';

export function MessagePage({ params }: PageProps) {
  const { data: m, error, again } = useLoad(() => api.get<OutboxMessage>(`/outbox/${params.id}`));
  const [asking, setAsking] = useState<'cancel' | 'anew' | null>(null);
  const action = useAction();
  if (!m) return <Page footer={<Back to="/sap/outbox" />}><Waiting error={error} again={again} /></Page>;

  const close = () => setAsking(null), refused = m.status === 'SAP ไม่รับ', open = refused || m.status === 'รอส่ง';
  const needsNewDay = refused && meaningOf(codeOf(m.sapMsg, m.lastError)).then === 'anew';
  const retry = () => action.run(async () => { await api.post(`/outbox/${m.messageId}/retry`); await again(); });
  return (
    <Page wide error={action.error || error} footer={<>
      <Back to="/sap/outbox" />
      {m.mayAct && open && <Button onClick={() => setAsking('cancel')}>ยกเลิกรายการ</Button>}
      {m.mayAct && needsNewDay && <Button design="Emphasized" onClick={() => setAsking('anew')}>ส่งใหม่ด้วยวันที่อื่น</Button>}
      {m.mayAct && refused && !needsNewDay && <Button design="Emphasized" disabled={action.busy} onClick={retry}>ส่งซ้ำ</Button>}
    </>}>
      <header className="card queue-head">
        <Title size="H4" wrappingType="Normal">{thai(subject(m), `ของ${m.itemName}`)}</Title>
        <ObjectStatus state={tone(m.status)} showDefaultIcon>{m.status}</ObjectStatus>
        <small>SAP {m.companyCode} / {assetNo(m)} · รายการ {m.messageId} · ส่งไป {m.tries} ครั้ง</small>
      </header>
      <NextStep message={m} />
      <ValueTable message={m} />
      <Card title="ที่มาและคำตอบ" rows={[
        ['วันที่มีผล', day(m.effectiveOn)], ['เกิดจาก', <Origin message={m} />],
        ['ส่งครั้งล่าสุด', m.sentAt ? time(m.sentAt) : 'ยังไม่ได้ส่ง'],
        [m.tries ? 'ข้อความเต็ม' : 'คำตอบครั้งก่อน', fullText(m)],
      ]} />
      {asking === 'cancel' && <CancelDialog message={m} onClose={close} onDone={() => { close(); again(); }} />}
      {asking === 'anew' && <AnewDialog message={m} onClose={close} />}
    </Page>
  );
}

/** What the last answer means and who has to do what, in one strip. */
function NextStep({ message: m }: { message: OutboxMessage }) {
  const { text, who } = answer(m), meaning = meaningOf(codeOf(m.sapMsg, m.lastError));
  if (m.status === 'ส่งแล้ว') return <Strip>{text} อ่านซ้ำแล้วค่าตรงกับที่ส่ง</Strip>;
  if (m.status === 'ยกเลิก') return <Strip>ยกเลิกแล้ว {text}</Strip>;
  if (m.waitsFor) return <Strip>{text} <GoLink to={`/sap/outbox/${m.waitsFor}`}>เปิดรายการ {m.waitsFor}</GoLink></Strip>;
  if (m.status === 'รอส่ง' && (!m.tries || meaning.then === 'again'))
    return <Strip design={m.late ? 'Critical' : 'Information'}>{text}{!m.heldBy && ' ระบบจะส่งเองในรอบถัดไป'}</Strip>;
  return <Strip design="Negative">{text} {meaning.next}<small>คนที่ต้องทำ {who}</small></Strip>;
}
function Origin({ message: { origin: o } }: { message: OutboxMessage }) {
  const by = o.by && ` โดย${o.by}`;
  if (o.requestNo) return <Text>คำขอ <GoLink to={`/requests/${o.requestNo}`}>{o.requestNo}</GoLink>{by}</Text>;
  if (o.conflictId) return <Text>ผลตัดสินข้อมูลที่ไม่ตรงกับ SAP{by}</Text>;
  return <Text>{o.roundNo ? `ปิดรอบตรวจนับ ${o.roundNo}` : 'แก้ข้อมูลที่หน้าเครื่อง หรือช่องนี้ใน SAP ยังว่าง'}{by}</Text>;
}
