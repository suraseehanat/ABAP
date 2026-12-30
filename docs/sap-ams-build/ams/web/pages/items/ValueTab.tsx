// Amounts of the SAP number, one card per set of values. An amount never stands without its area, its kind and its two dates.
import type { ItemValues, SapNumber, SapValue } from '../../../shared/types.ts';
import { api } from '../../api.ts';
import { assetNo, Card, day, Empty, money, Strip, time, useLoad, Waiting } from '../../ui.tsx';

const AREA: Record<string, string> = { '01': 'บัญชี', '15': 'ภาษี' };

export function ValueTab({ itemId }: { itemId: string }) {
  const { data, error } = useLoad(() => api.get<ItemValues>(`/items/${itemId}/values`));
  if (error) return <Strip design="Negative">{error}</Strip>;
  if (!data) return <Waiting />;
  if (!data.number) return <Empty title="ยังไม่มีเลข SAP" hint="มูลค่าจะขึ้นหลังบัญชีจับคู่เลขสินทรัพย์ให้" />;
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
  <Card title={`Area ${v.area} ${AREA[v.area] ?? ''}`} rows={[
    ['ยอดนี้คือ', `${v.valueType === 'posted' ? 'ลงบัญชีแล้วถึง' : 'แผน ณ'} ${day(v.valueDate)}`],
    ['ราคาทุน', `${money(v.apc)} บาท`], ['มูลค่าสุทธิ', <b>{money(v.nbv)} บาท</b>],
    ['ค่าเสื่อมงวดนี้', v.periodDep ? `${money(v.periodDep)} บาท` : undefined],
    ['จาก SAP', `${number.companyCode} / ${assetNo(number)}`], ['อ่านเมื่อ', time(v.readAt)],
  ]} />
);
