import '@ui5/webcomponents-icons/dist/refresh.js';
import { Bar, Button, Label, MessageStrip, ObjectStatus, Text, Title } from '@ui5/webcomponents-react';
import { useState } from 'react';
import type { Machine } from '../shared/types.ts';
import { refresh, text } from './api.ts';

const short = (n: string) => n.replace(/^0+(?=.)/, '');          // zeros are cut for the eye only
const when = (iso: string) => new Intl.DateTimeFormat('en-GB', {
  timeZone: 'Asia/Bangkok', day: '2-digit', month: '2-digit', year: 'numeric', hour: '2-digit', minute: '2-digit',
}).format(new Date(iso)).replace(',', '').replaceAll('/', '.');

export function MachinePage({ machine: m, onChange, onNext }: {
  machine: Machine; onChange: (m: Machine) => void; onNext: () => void;
}) {
  const [busy, setBusy] = useState(false);
  const [problem, setProblem] = useState('');
  const same = !m.sap || (m.sap.plant === m.plant && m.sap.location === m.location && m.sap.room === m.room);

  async function readAgain() {
    setBusy(true);
    setProblem('');
    try { onChange(await refresh(m.itemId)); } catch (e) { setProblem(text(e)); } finally { setBusy(false); }
  }

  const card = (title: string, rows: [string, string][]) => (
    <section className="card">
      <Title level="H5">{title}</Title>
      <dl>{rows.map(([label, value]) => <div key={label}><dt><Label>{label}</Label></dt><dd><Text>{value}</Text></dd></div>)}</dl>
    </section>
  );

  return (
    <div className="page">
      <Bar design="Header"><Title level="H5">หน้าเครื่อง</Title></Bar>
      <div className="head">
        <Title level="H3" wrappingType="Normal">{m.name}</Title>
        <small>{m.tagNo} · serial {m.serialNo || '-'}</small>
        <ObjectStatus state="Positive" showDefaultIcon>{m.status}</ObjectStatus>
      </div>
      <main>
        {problem && <MessageStrip design="Critical" hideCloseButton>{problem}</MessageStrip>}
        {!same && <MessageStrip design="Critical" hideCloseButton>
          ที่ตั้งไม่ตรงกับ SAP ซึ่งบอกว่าอยู่ {m.sap!.location} / {m.sap!.room}
        </MessageStrip>}
        {card('อยู่ที่ไหน', [
          ['ที่ตั้ง / ห้อง', `${m.location} / ${m.room}`],
          ['ติดต่อ', m.keeper],
        ])}
        {card('ใน SAP', m.sap ? [
          ['สินทรัพย์', `${short(m.sap.assetNo)}-${short(m.sap.subNo)}`],
          ['Cost center', short(m.sap.costCenter)],
          ['ที่ตั้ง / ห้อง', `${m.sap.location} / ${m.sap.room}`],
          ['อ่านเมื่อ', when(m.sap.readAt)],
        ] : [['สินทรัพย์', 'ยังไม่มีเลข SAP']])}
      </main>
      <footer>
        <Bar design="FloatingFooter"
          startContent={<Button design="Transparent" icon="refresh" disabled={!m.sap || busy} onClick={readAgain}>
            {busy ? 'กำลังอ่าน' : 'อ่านใหม่'}
          </Button>}
          endContent={<Button design="Emphasized" onClick={onNext}>สแกนชิ้นถัดไป</Button>} />
      </footer>
    </div>
  );
}
