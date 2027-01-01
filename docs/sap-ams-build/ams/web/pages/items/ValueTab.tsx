// Amounts of the SAP number, one card per set of values. An amount never stands without its area, its kind and its two dates.
import type { ItemValues, SapNumber, SapValue } from '../../../shared/types.ts';
import { api } from '../../api.ts';
import { assetNo, Card, day, Empty, money, Strip, time, useLoad, Waiting } from '../../ui.tsx';

const AREA: Record<string, string> = { '01': 'บัญชี', '15': 'ภาษี' };

export function ValueTab({ itemId }: { itemId: string }) {
  const { data, error, again } = useLoad(() => api.get<ItemValues>(`/items/${itemId}/values`));
  if (!data) return <Waiting error={error} again={again} />;
  if (!data.number) return <Empty title="ยังไม่มีเลข SAP"
    hint="ถ้าบัญชีมีเลขสินทรัพย์ของชิ้นนี้แล้ว แจ้งผู้ดูแลระบบ AMS ให้ใส่เลข แล้วมูลค่าจะขึ้น" />;
  if (!data.values.length) return <Empty title="ยังไม่ได้อ่านมูลค่าจาก SAP" hint="กดอ่านใหม่ หรือรอรอบอ่านเช้า" />;
  const shared = data.number.items > 1, posted = data.values.some(v => v.valueType === 'posted');
  return (
    <>
      {shared && <Strip>
        ยอดของทั้งเลข {assetNo(data.number)} ซึ่ง {data.number.items} ชิ้นใช้ร่วมกัน SAP ไม่มีมูลค่าแยกทีละชิ้น
      </Strip>}
      {!posted && <Strip>ยอดที่ลงบัญชีแล้วจะขึ้นหลังบัญชียืนยันงวด ตอนนี้มีแต่แผนสิ้นปี</Strip>}
      <div className="item-cards">
        {data.values.map(v => <Value key={v.area + v.valueType} value={v} number={data.number!} />)}
      </div>
    </>
  );
}
const Value = ({ value: v, number }: { value: SapValue; number: SapNumber }) => (
  <Card title={`${v.valueType === 'posted' ? 'ลงบัญชีแล้ว' : 'แผนสิ้นปี'} · area ${v.area} ${AREA[v.area] ?? ''}`} rows={[
    [v.valueType === 'posted' ? 'ถึงวันที่' : 'ณ วันที่', day(v.valueDate)],
    ['ราคาทุน', `${money(v.apc)} บาท`], ['มูลค่าสุทธิ', <b>{money(v.nbv)} บาท</b>],
    ['ค่าเสื่อมงวดนี้', v.periodDep ? `${money(v.periodDep)} บาท` : undefined],
    ['จาก SAP', `${number.companyCode} / ${assetNo(number)}`], ['อ่านเมื่อ', time(v.readAt)],
  ]} />
);
