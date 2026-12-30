import { Table, TableCell, TableHeaderCell, TableHeaderRow, TableRow } from '@ui5/webcomponents-react';
import type { InSap, OutboxMessage } from '../../../shared/types.ts';
import { api } from '../../api.ts';
import { Strip, time, useLoad } from '../../ui.tsx';
import { SAP_FIELD, shown } from './words.ts';

/** What was sent beside what SAP has now. The page asks SAP while it is open: somebody may have repaired it there. */
export function ValueTable({ message: m }: { message: OutboxMessage }) {
  const { data: now, error } = useLoad(() => api.get<InSap>(`/outbox/${m.messageId}/sap`), [m.messageId, m.status]);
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
      {now && !now.live && <Strip design="Critical">SAP ไม่ตอบ ค่าทางขวาอ่านไว้เมื่อ {time(now.readAt) || '-'}</Strip>}
    </section>
  );
}
