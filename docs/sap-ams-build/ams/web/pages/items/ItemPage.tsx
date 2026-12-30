// The page of one machine: what it is and where, then four tabs. Who may not see it in full gets the name and whom to ask.
import '@ui5/webcomponents-icons/dist/refresh.js';
import '@ui5/webcomponents-icons/dist/product.js';
import { Avatar, Button, ObjectStatus, Tab, TabContainer, Title } from '@ui5/webcomponents-react';
import { useState } from 'react';
import type { ItemPage as Item } from '../../../shared/types.ts';
import { api } from '../../api.ts';
import type { PageProps } from '../../pages.ts';
import { go } from '../../router.ts';
import { assetNo, Card, Page, place, tone, useAction, useLoad, Waiting } from '../../ui.tsx';
import { DetailTab } from './DetailTab.tsx';
import { FileTab } from './FileTab.tsx';
import { HistoryTab } from './HistoryTab.tsx';
import { Notices } from './Notices.tsx';
import { ValueTab } from './ValueTab.tsx';
import './items.css';

export function ItemPage({ params, query }: PageProps) {
  const { data: item, error, busy, again } = useLoad(() => api.get<Item>(`/items/${params.id}`));
  const [version, setVersion] = useState(0);            // counts up when SAP was read again, so that the open tab loads again
  const sap = useAction();
  const readAgain = () => sap.run(async () => {
    await api.post(`/items/${params.id}/refresh`);
    await again();
    setVersion(version + 1);
  });
  if (!item) return (
    <Page error={error}>
      {error ? <><Button onClick={again}>ลองใหม่</Button><Button onClick={() => go('/items')}>ค้นหาของ</Button></> : <Waiting />}
    </Page>
  );

  const ask = (type: string) => go('/requests/new?' + new URLSearchParams({ item: item.itemId, type }));
  const inSap = item.number && !item.number.validTo;    // a number that is closed does not change any more
  const mayAsk = !item.openRequest && (item.may.handOver || item.may.move);
  const buttons = (inSap || mayAsk || item.may.writeOff) && (
    <>
      {inSap && <Button design="Transparent" icon="refresh" disabled={sap.busy} onClick={readAgain}>
        {sap.busy ? 'กำลังอ่าน' : 'อ่านใหม่'}
      </Button>}
      {!item.openRequest && item.may.writeOff && <Button onClick={() => ask('ตัดออก')}>ขอตัดออก</Button>}
      {mayAsk && item.may.handOver && <Button onClick={() => ask('ส่งมอบ')}>ส่งมอบ</Button>}
      {mayAsk && item.may.move && <Button design="Emphasized" onClick={() => ask('ย้ายที่')}>ขอย้ายที่</Button>}
    </>
  );
  return (
    <Page wide error={error ?? sap.error} busy={busy} footer={buttons}>
      <Head item={item} />
      <Notices item={item} />
      {item.may.see
        ? <Tabs item={item} open={query.get('tab')} version={version} onChange={again} />
        : <Card title="ติดต่อเรื่องของชิ้นนี้" rows={[['ผู้ดูแลพื้นที่', item.keeper], ['ที่ตั้ง', item.location]]} />}
    </Page>
  );
}

const Head = ({ item }: { item: Item }) => (
  <header className="card item-head">
    <Avatar shape="Square" size="L" icon="product">
      {item.photo && <img src={`/api/files/${item.photo}`} alt={`รูปของ ${item.name}`} />}
    </Avatar>
    <div>
      <Title level="H3" size="H4" wrappingType="Normal">{item.name}</Title>
      <small>{item.tagNo ?? 'ไม่มีป้าย'} · {item.itemId}</small>
      <ObjectStatus state={tone(item.status)} showDefaultIcon>{item.status}</ObjectStatus>
    </div>
    {item.may.see && <Card rows={[
      ['ที่ตั้ง', place(item)], ['ผู้ถือครอง', item.holderNo || undefined], ['ผู้ดูแลพื้นที่', item.keeper],
      ['ทางบัญชี', item.accountStatus], ['เลข SAP', item.number ? assetNo(item.number) : undefined],
    ]} />}
  </header>
);

interface TabsProps { item: Item; open: string | null; version: number; onChange: () => void }
function Tabs({ item, open, version, onChange }: TabsProps) {
  const tabs = [
    { name: 'ข้อมูลเครื่อง', body: <DetailTab item={item} onChange={onChange} /> },
    ...(item.may.money ? [{ name: 'มูลค่า', body: <ValueTab itemId={item.itemId} /> }] : []),
    { name: 'ประวัติ', body: <HistoryTab itemId={item.itemId} /> },
    { name: 'รูปและเอกสาร', body: <FileTab item={item} onAdded={onChange} /> },
  ];
  const now = tabs.find(t => t.name === open) ?? tabs[0];
  return (
    <TabContainer className="item-tabs" contentBackgroundDesign="Transparent"
      onTabSelect={e => go(`/items/${item.itemId}?` + new URLSearchParams({ tab: tabs[e.detail.tabIndex].name }), true)}>
      {tabs.map(t => (
        <Tab key={t.name} text={t.name} selected={t === now}>
          {t === now && <div key={version} className="item-tab">{t.body}</div>}
        </Tab>
      ))}
    </TabContainer>
  );
}
