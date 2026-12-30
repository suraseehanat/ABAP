// The list as a file for Excel. It is made from the answers of the same API, so it holds nothing the screen could not show.
import type { ItemList } from '../../../shared/types.ts';
import { assetNo } from '../../ui.tsx';

type Entry = ItemList['items'][number];
const COLUMNS: [string, (i: Entry) => string | null | undefined][] = [
  ['เลขชิ้น', i => i.itemId], ['เลขป้าย', i => i.tagNo], ['ชื่อ', i => i.name],
  ['ประเภท', i => i.category], ['Serial number', i => i.serialNo], ['โรงงาน', i => i.plant],
  ['ที่ตั้ง', i => i.location], ['ห้อง', i => i.room], ['ผู้ถือครอง', i => i.holderNo],
  ['สถานะของชิ้น', i => i.status], ['สถานะทางบัญชี', i => i.accountStatus],
  ['เลข SAP', i => i.number && assetNo(i.number)],
];
/** Excel would run a text that starts with = or + as a formula, a quote in front keeps it a text. */
const cell = (v: string | null | undefined) => `"${(v ?? '').replace(/^(?=[=+\-@\t\r])/, "'").replaceAll('"', '""')}"`;

const MARK = '\uFEFF';                                 // without it Excel shows Thai as noise
export const toCsv = (items: Entry[]) =>
  MARK + [COLUMNS.map(([title]) => title), ...items.map(i => COLUMNS.map(([, value]) => value(i)))]
    .map(row => row.map(cell).join(',') + '\r\n').join('');

export function download(name: string, text: string) {
  const file = new Blob([text], { type: 'text/csv;charset=utf-8' });
  const link = Object.assign(document.createElement('a'), { download: name, href: URL.createObjectURL(file) });
  link.click();
  URL.revokeObjectURL(link.href);
}
