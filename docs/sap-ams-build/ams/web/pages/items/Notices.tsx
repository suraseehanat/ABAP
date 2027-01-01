// What stands in the way of this item, above the tabs: it is retired, it is in a request, or SAP says something else.
import type { ItemPage } from '../../../shared/types.ts';
import { say } from '../../../shared/messages.ts';
import { differences } from './compare.ts';
import { GoLink } from './GoLink.tsx';
import { FIELD } from './history.ts';
import { Strip } from '../../ui.tsx';

export function Notices({ item }: { item: ItemPage }) {
  const other = differences(item), request = item.openRequest;
  return (
    <>
      {!item.may.see && <Strip>{say('item_hidden')}</Strip>}
      {item.may.see && item.status === 'ตัดออกแล้ว' && <Strip>{say('item_closed')}</Strip>}
      {request && <Strip>
        อยู่ในคำขอ{request.type} <GoLink to={'/requests/' + request.requestNo}>{request.requestNo}</GoLink> {request.status}
      </Strip>}
      {other.length > 0 && <Strip design="Critical">
        {other.map(d => <div key={d.field}>{FIELD[d.field]} ไม่ตรงกัน AMS คือ {d.ams || 'ว่าง'} SAP คือ {d.sap || 'ว่าง'}</div>)}
        <WhatNext item={item} />
      </Strip>}
    </>
  );
}
function WhatNext({ item }: { item: ItemPage }) {
  if (item.sending === 'รอส่ง') return <>AMS จะส่งค่าของ AMS เข้า SAP ในรอบถัดไป</>;
  if (item.sending === 'SAP ไม่รับ') return <>ส่งไปแล้วแต่ SAP ไม่รับ ผู้ดูแลระบบ AMS ต้องแก้ก่อน</>;
  return <><GoLink to="/conflicts">ดูเรื่องที่ต้องตรวจ</GoLink> ถ้ายังไม่มี รอบอ่านเช้าจะเปิดเรื่องให้</>;
}
