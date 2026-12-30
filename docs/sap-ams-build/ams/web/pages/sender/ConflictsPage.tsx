// AMS and SAP disagree about a thing. First the questions this user has to answer, then those of others, then the results.
import { Button, ObjectStatus, Title } from '@ui5/webcomponents-react';
import type { ConflictCase } from '../../../shared/types.ts';
import { api } from '../../api.ts';
import type { PageProps } from '../../pages.ts';
import { go } from '../../router.ts';
import { Empty, Page, useLoad, Waiting } from '../../ui.tsx';
import { ConflictPage } from './ConflictPage.tsx';
import { stateOf, toneOf, valueText } from './differ.ts';

export function ConflictsPage({ query }: PageProps) {
  const { data, error, busy, again } = useLoad(() => api.get<ConflictCase[]>('/conflicts'));
  if (!data) return <Page error={error}>{error ? <Button onClick={again}>ลองใหม่</Button> : <Waiting />}</Page>;
  const one = data.find(c => String(c.conflictId) === query.get('id'));     // in the address, so that "back" leads to the list
  if (one) return <ConflictPage key={one.conflictId} conflict={one} error={error} again={again} />;

  const closed = data.filter(c => c.status === 'ปิดแล้ว'), open = data.filter(c => c.status !== 'ปิดแล้ว');
  const mine = open.filter(c => c.mine && !c.decision), others = open.filter(c => !mine.includes(c));
  return (
    <Page error={error} busy={busy}>
      {!open.length && <Empty title="ไม่มีเรื่องที่ต้องตรวจ"
        hint="รอบอ่านทุกเช้าเทียบ AMS กับ SAP ถ้าไม่ตรงกัน เรื่องจะขึ้นที่นี่" />}
      <Group title={`รอคุณ ${mine.length} เรื่อง`} cases={mine} />
      <Group title={`รอคนอื่นหรือรอ SAP ${others.length} เรื่อง`} cases={others} />
      <Group title="ปิดแล้วใน 30 วันที่ผ่านมา" cases={closed} />
    </Page>
  );
}
const pathOf = (c: ConflictCase) => `/conflicts?id=${c.conflictId}`;
const Group = ({ title, cases }: { title: string; cases: ConflictCase[] }) => cases.length > 0 && (
  <section className="card differ-list">
    <Title level="H5">{title}</Title>
    {cases.map(c => (
      <a key={c.conflictId} href={pathOf(c)} onClick={e => { e.preventDefault(); go(pathOf(c)); }}>
        <span>{c.about} ของ{c.itemName}</span>
        <small>AMS {valueText(c, c.ams)} · SAP {valueText(c, c.sap)}</small>
        <ObjectStatus state={toneOf(c)}>{stateOf(c)}</ObjectStatus>
      </a>
    ))}
  </section>
);
