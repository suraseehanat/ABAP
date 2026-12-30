// Two owners, two cards: what the shop floor keeps in AMS, and the copy of what accounting keeps in SAP.
import '@ui5/webcomponents-icons/dist/edit.js';
import '@ui5/webcomponents-icons/dist/print.js';
import { Button, ObjectStatus, Text } from '@ui5/webcomponents-react';
import { useState } from 'react';
import type { ItemPage } from '../../../shared/types.ts';
import { go } from '../../router.ts';
import { assetNo, Card, day, place, short, time } from '../../ui.tsx';
import { differences } from './compare.ts';
import { CorrectDialog } from './CorrectDialog.tsx';
import { GoLink } from './GoLink.tsx';

export function DetailTab({ item, onChange }: { item: ItemPage; onChange: () => void }) {
  const [correcting, setCorrecting] = useState(false);
  return (
    <div className="item-cards">
      <Card title="ข้อมูลของ AMS" rows={[
        ['ประเภท', item.category], ['Serial number', item.serialNo], ['ที่ตั้ง', place(item)], ['ผู้ถือครอง', item.holderNo],
        ['วันที่ได้มา', day(item.receivedOn)], ['วันที่พร้อมใช้', day(item.readyOn)], ['หมดประกัน', day(item.warrantyEnd)],
        ['ติดอยู่ด้วยกัน', item.related?.length ? <Related item={item} /> : undefined],
      ]}>
        {item.may.correct && <Button icon="edit" design="Transparent" onClick={() => setCorrecting(true)}>แก้ข้อมูล</Button>}
        {item.may.correct && item.tagNo && <Button icon="print" design="Transparent"
          onClick={() => go(`/labels/reprint?tag=${item.tagNo}`)}>ป้ายไหม้หรือหลุด</Button>}
      </Card>
      <SapCard item={item} />
      {correcting && <CorrectDialog item={item} onClose={() => { setCorrecting(false); onChange(); }} />}
    </div>
  );
}
const Related = ({ item }: { item: ItemPage }) => (
  <>{item.related!.map(r => (
    <div key={r.itemId}>
      <GoLink to={'/items/' + r.itemId}>{r.name}</GoLink> <span className="unbroken">{r.tagNo}</span>
    </div>
  ))}</>
);

function SapCard({ item }: { item: ItemPage }) {
  const { sap, number } = item;
  if (!number) return <Card title="สำเนาจาก SAP"><Text>{item.accountStatus}</Text></Card>;
  const no = `${number.companyCode} / ${assetNo(number)}`;
  if (!sap) return (
    <Card title="สำเนาจาก SAP" rows={[['เลขสินทรัพย์', no], ['ใช้ถึงวันที่', number.validTo ? day(number.validTo) : undefined]]}>
      {!number.validTo && <Text>ยังไม่เคยอ่านเลขนี้จาก SAP กดอ่านใหม่ หรือรอรอบอ่านเช้า</Text>}
    </Card>
  );
  const other = new Set(differences(item).map(d => d.field));
  const seen = (fields: string[], text: string) =>
    fields.some(f => other.has(f)) ? <ObjectStatus state="Critical" showDefaultIcon>{text}</ObjectStatus> : text;
  const shared = number.items > 1 ? <GoLink to={`/items?q=${assetNo(number)}`}>{number.items} ชิ้นในเลขนี้</GoLink> : undefined;
  return (
    <Card title="สำเนาจาก SAP" rows={[
      ['เลขสินทรัพย์', no], ['ใช้ร่วมกัน', shared],
      ['ชื่อใน SAP', sap.description], ['Asset class', short(sap.assetClass)],
      ['Cost center', [short(sap.costCenter), item.costCenterName].filter(Boolean).join(' ')],
      ['ที่ตั้ง', seen(['plant', 'location', 'room'], place(sap))],
      ['ผู้ถือครอง', seen(['holder_no'], short(sap.holderNo) || '-')],
      ['เลขป้าย', seen(['tag_no'], sap.tagNo || '-')], ['Serial number', seen(['serial_no'], sap.serialNo || '-')],
      ['จำนวน', sap.quantity ? String(Number(sap.quantity)) : undefined], ['มีมูลค่าเมื่อ', day(sap.firstAcqDate)],
      ['ตัดออกเมื่อ', sap.deactivationDate ? day(sap.deactivationDate) : undefined],
    ]}>
      <small>อ่านจาก SAP เมื่อ {time(sap.readAt)} แก้ที่นี่ไม่ได้</small>
    </Card>
  );
}
