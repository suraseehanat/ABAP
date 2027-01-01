import { Table, TableCell, TableHeaderCell, TableHeaderRow, TableRow } from '@ui5/webcomponents-react';
import { say } from '../../../shared/messages.ts';
import type { InSap, OutboxMessage } from '../../../shared/types.ts';
import { Strip, time } from '../../ui.tsx';
import { SAP_FIELD, shown } from './words.ts';

interface Props { message: OutboxMessage; sap?: InSap; error?: string }
/** What was sent beside what SAP has now. */
export function ValueTable({ message: m, sap: now, error }: Props) {
  const inSap = (field: string) => {
    if (!now) return error ? '-' : 'กำลังอ่าน';
    return field in now.values ? shown(field, now.values[field]) : 'AMS ไม่ได้อ่านช่องนี้';      // not the same as empty
  };
  return (
    <section className="card queue">
      <Table headerRow={
        <TableHeaderRow>
          <TableHeaderCell>ช่องใน SAP</TableHeaderCell>
          <TableHeaderCell>ค่าที่ส่ง</TableHeaderCell>
          <TableHeaderCell>ใน SAP ตอนนี้</TableHeaderCell>
        </TableHeaderRow>}>
        {Object.keys(SAP_FIELD).filter(field => field in m.payload).map(field => (
          <TableRow key={field} rowKey={field}>
            <TableCell>{SAP_FIELD[field]}</TableCell>
            <TableCell>{shown(field, m.payload[field])}</TableCell>
            <TableCell>{inSap(field)}</TableCell>
          </TableRow>
        ))}
      </Table>
      {now && !now.live && <OldValues sap={now} />}
    </section>
  );
}
/** SAP was silent, or it did answer and refused. That is work for different people. */
function OldValues({ sap: { error, readAt } }: { sap: InSap }) {
  const old = `ค่าทางขวาอ่านไว้เมื่อ ${time(readAt) || '-'}`;
  if (error === 'sap_unreachable') return <Strip design="Critical">SAP ไม่ตอบ {old}</Strip>;
  return <Strip design="Critical">{say(error ?? 'server')}<small>{old}</small></Strip>;
}
