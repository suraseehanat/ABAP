// What was seen at the thing, with photos, and what the decision will do. When neither side fits, it says where to go on.
import { Button, Title } from '@ui5/webcomponents-react';
import { SEEN_PHOTO, type ConflictCase } from '../../../shared/types.ts';
import { sendPhoto } from '../../photo.ts';
import { Strip, time } from '../../ui.tsx';
import { PhotoButton } from '../count/parts.tsx';
import { GoLink } from '../items/GoLink.tsx';
import { valueText } from './differ.ts';

export function Evidence({ conflict: c, asking, onAgain, onPhoto }: {
  conflict: ConflictCase; asking: boolean; onAgain: () => void; onPhoto: () => Promise<void>;
}) {
  const add = async (photo: Blob) => {
    await sendPhoto(`/items/${c.itemId}/files?kind=${encodeURIComponent(SEEN_PHOTO)}`, photo);
    await onPhoto();
  };
  return (
    <section className="card differ-look">
      <Title level="H5">ผลการไปดูของ</Title>
      <div className="differ-seen">
        <b>{valueText(c, c.seen!.value)}</b>
        <small>{c.seen!.by} {time(c.seen!.at)}</small>
      </div>
      {c.photos.length > 0 && <div className="differ-photos">
        {c.photos.map(id => (
          <a key={id} href={`/api/files/${id}`} target="_blank"><img src={`/api/files/${id}`} alt={SEEN_PHOTO} /></a>
        ))}
      </div>}
      {asking && <Meaning conflict={c} />}
      {asking && <div className="queue-buttons">
        <Button design="Transparent" onClick={onAgain}>ดูใหม่</Button>
        <PhotoButton onPhoto={add}>ถ่ายรูปเก็บไว้</PhotoButton>
      </div>}
    </section>
  );
}
function Meaning({ conflict: c }: { conflict: ConflictCase }) {
  if (c.fits === 'AMS') return <p>
    ตรงกับ AMS ถ้ากดส่ง SAP จะเปลี่ยนเป็น {valueText(c, c.ams)} ในรอบถัดไป แจ้งบัญชีด้วย คนที่แก้จะได้ไม่แก้ซ้ำ
  </p>;
  if (c.fits === 'SAP') return <p>ตรงกับ SAP ถ้ากดแก้ AMS จะเปลี่ยนเป็น {valueText(c, c.sap)} และเก็บค่าเดิมไว้ในประวัติ</p>;
  if (c.about === 'Serial number') return <Strip design="Critical">
    ไม่ตรงทั้งสองระบบ แก้ serial number ที่<GoLink to={`/items/${c.itemId}`}>หน้าเครื่อง</GoLink> ก่อน แล้วกลับมาตัดสิน
  </Strip>;
  return <Strip design="Critical">ไม่ตรงทั้งสองระบบ ป้ายนี้อาจเป็นของชิ้นอื่น แจ้งผู้ดูแลระบบ AMS ก่อนแก้</Strip>;
}
