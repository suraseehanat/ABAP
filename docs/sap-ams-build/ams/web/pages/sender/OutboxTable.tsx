import { ObjectStatus, Table, TableCell, TableHeaderCell, TableHeaderRow, TableRow } from '@ui5/webcomponents-react';
import type { OutboxLine } from '../../../shared/types.ts';
import { assetNo, day, tone } from '../../ui.tsx';
import { GoLink } from '../items/GoLink.tsx';
import { answer, subject } from './words.ts';

/** On a PC the columns stand side by side. A phone folds them under the name. */
export const OutboxTable = ({ rows }: { rows: OutboxLine[] }) => (
  <Table overflowMode="Popin" headerRow={
    <TableHeaderRow>
      <TableHeaderCell minWidth="13rem">ของ</TableHeaderCell>
      <TableHeaderCell minWidth="12rem">เรื่องที่ส่ง</TableHeaderCell>
      <TableHeaderCell width="7rem">วันที่มีผล</TableHeaderCell>
      <TableHeaderCell width="8rem">สถานะ</TableHeaderCell>
      <TableHeaderCell width="6rem" horizontalAlign="End">ส่งกี่ครั้ง</TableHeaderCell>
      <TableHeaderCell minWidth="15rem">คำตอบล่าสุด</TableHeaderCell>
      <TableHeaderCell minWidth="9rem">ใครทำต่อ</TableHeaderCell>
    </TableHeaderRow>}>
    {rows.map(m => {
      const { code, text, who } = answer(m);
      return (
        <TableRow key={m.messageId} rowKey={String(m.messageId)}>
          <TableCell><div className="queue-two">
            <GoLink to={`/sap/outbox/${m.messageId}`}>{m.itemName}{m.items > 1 && ` ${m.items} ชิ้น`}</GoLink>
            <small>{assetNo(m)}</small>
          </div></TableCell>
          <TableCell>{subject(m)}</TableCell>
          <TableCell>{day(m.effectiveOn)}</TableCell>
          <TableCell><div className="queue-two">
            <ObjectStatus state={tone(m.status)}>{m.status}</ObjectStatus>
            {m.late && <small className="late">เกิน 1 ชั่วโมง</small>}
          </div></TableCell>
          <TableCell>{m.tries}</TableCell>
          <TableCell><div className="queue-two">{code && <span>{code}</span>}<small>{text}</small></div></TableCell>
          <TableCell>{who}</TableCell>
        </TableRow>
      );
    })}
  </Table>
);
