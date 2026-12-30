import { ObjectStatus, Table, TableCell, TableRow } from '@ui5/webcomponents-react';
import { codeOf, meaningOf } from '../../../shared/sap-messages.ts';
import type { CountDate, RoundView } from '../../../shared/types.ts';
import { api } from '../../api.ts';
import { assetNo, day, Strip, tone, useLoad, Waiting } from '../../ui.tsx';
import { heads, type Head } from './cells.tsx';

const HEADS: Head[] = [
  ['เลขสินทรัพย์', '8rem'], ['ของ', '14rem', '28%'], ['วันที่นับล่าสุด', '8rem'],
  ['การส่ง', '8rem'], ['หมายเหตุ', '14rem', '32%'],
];

/** One line for each SAP number: the date SAP gets, or why it gets none. Before closing this is a preview. */
export function RoundSap({ round }: { round: RoundView }) {
  const { data, error } = useLoad(() => api.get<CountDate[]>(`/rounds/${round.roundNo}/sap`), [round.roundNo, round.status]);
  if (!data) return error ? <Strip design="Negative">{error}</Strip> : <Waiting />;
  const state = (n: CountDate) => n.status ?? (n.day && !round.closedAt ? 'รอปิดรอบ' : 'ไม่ส่ง');
  const answer = (n: CountDate) => n.lastError ? meaningOf(codeOf(n.sapMsg, n.lastError)).what : '-';
  const why = (n: CountDate) => n.day ? answer(n) : 'ไม่มีใครเห็นของในรอบนี้ SAP จึงเก็บวันที่ของรอบก่อนไว้';
  return (
    <div className="count-summary">
      {!round.closedAt && <Strip>ระบบส่งวันที่นับหลังปิดรอบ วันที่คือวันที่เห็นของครั้งล่าสุด ไม่ใช่วันที่ปิดรอบ</Strip>}
      <Table overflowMode="Popin" noDataText="ยังไม่มีทะเบียนในรอบนี้ รายการจะขึ้นเมื่อกดเริ่มนับ" headerRow={heads(HEADS)}>
        {data.map(n => (
          <TableRow key={assetNo(n)} rowKey={assetNo(n)}>
            <TableCell>{assetNo(n)}</TableCell>
            <TableCell>{n.name}{n.items > 1 && ` ${n.items} ชิ้น`}</TableCell>
            <TableCell>{day(n.day) || '-'}</TableCell>
            <TableCell><ObjectStatus state={tone(state(n))}>{state(n)}</ObjectStatus></TableCell>
            <TableCell>{why(n)}</TableCell>
          </TableRow>
        ))}
      </Table>
    </div>
  );
}
