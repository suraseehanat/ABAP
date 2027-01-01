// The same rows twice: a table with columns where there is room, a compact list for one thumb on the phone.
import {
  List, ListItemCustom, ObjectStatus, Table, TableCell, TableHeaderCell, TableHeaderRow, TableRow, Text,
} from '@ui5/webcomponents-react';
import { useEffect, useState } from 'react';
import type { ItemList } from '../../../shared/types.ts';
import { go } from '../../router.ts';
import { assetNo, place, tone } from '../../ui.tsx';
import { GoLink } from './GoLink.tsx';

const WIDE = matchMedia('(min-width: 60rem)');
function useWide() {
  const [wide, setWide] = useState(WIDE.matches);
  useEffect(() => {
    const read = () => setWide(WIDE.matches);
    WIDE.addEventListener('change', read);
    return () => WIDE.removeEventListener('change', read);
  }, []);
  return wide;
}
type Rows = { items: ItemList['items'] };
export const ItemRows = ({ items }: Rows) => useWide() ? <ItemTable items={items} /> : <PhoneList items={items} />;

const PhoneList = ({ items }: Rows) => (
  <List separators="Inner" onItemClick={e => go('/items/' + (e.detail.item as HTMLElement).dataset.id)}>
    {items.map(i => (
      <ListItemCustom key={i.itemId} data-id={i.itemId} type="Navigation" accessibleName={`${i.name} ${i.tagNo ?? ''}`}>
        <div className="item-row">
          <Text>{i.name}</Text>
          <small>{i.tagNo ?? 'ไม่มีป้าย'} · {place(i)}</small>
          <ObjectStatus state={tone(i.status)}>{i.status}</ObjectStatus>
        </div>
      </ListItemCustom>
    ))}
  </List>
);
const ItemTable = ({ items }: Rows) => (
  <Table onRowClick={e => go('/items/' + (e.detail.row as HTMLElement).dataset.id)} headerRow={
    <TableHeaderRow sticky>
      <TableHeaderCell width="30%">ของ</TableHeaderCell>
      <TableHeaderCell>ที่ตั้ง</TableHeaderCell>
      <TableHeaderCell>ผู้ถือครอง</TableHeaderCell>
      <TableHeaderCell>สถานะของชิ้น</TableHeaderCell>
      <TableHeaderCell width="20%">สถานะทางบัญชี</TableHeaderCell>
      <TableHeaderCell>เลข SAP</TableHeaderCell>
    </TableHeaderRow>
  }>
    {items.map(i => (
      <TableRow key={i.itemId} rowKey={i.itemId} data-id={i.itemId} interactive>
        <TableCell>
          <div className="item-name">
            <GoLink to={'/items/' + i.itemId}>{i.name}</GoLink>
            <small>{i.tagNo ?? 'ไม่มีป้าย'}</small>
          </div>
        </TableCell>
        <TableCell><Text>{place(i)}</Text></TableCell>
        <TableCell><Text>{i.holderNo ?? '-'}</Text></TableCell>
        <TableCell><ObjectStatus state={tone(i.status)}>{i.status}</ObjectStatus></TableCell>
        <TableCell><Text>{i.accountStatus}</Text></TableCell>
        <TableCell><Text>{i.number ? assetNo(i.number) : '-'}</Text></TableCell>
      </TableRow>
    ))}
  </Table>
);
