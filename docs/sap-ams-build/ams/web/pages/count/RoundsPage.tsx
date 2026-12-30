import { Button, ObjectStatus, Table, TableCell, TableRow } from '@ui5/webcomponents-react';
import { useState } from 'react';
import type { RoundRow } from '../../../shared/types.ts';
import { api } from '../../api.ts';
import type { PageProps } from '../../pages.ts';
import { go } from '../../router.ts';
import { day, Empty, Page, tone, useLoad, Waiting } from '../../ui.tsx';
import { heads, rowOf, type Head } from './cells.tsx';
import { RoundForm } from './RoundForm.tsx';

const HEADS: Head[] = [
  ['รอบ', '9rem'], ['โรงงาน', '12rem'], ['สถานะ', '8rem'],
  ['ต้องนับ', '6rem', undefined, true], ['เปิดรอบ', '7rem'], ['ปิดรอบ', '7rem'],
];

/** All rounds, the newest first. Accounting opens a new one here. */
export function RoundsPage({ user }: PageProps) {
  const { data, error, busy, again } = useLoad(() => api.get<RoundRow[]>('/rounds'));
  const [form, setForm] = useState(false);
  const accounting = user.roles.some(r => r.role === 'บัญชีสินทรัพย์');
  if (!data) return <Page><Waiting error={error} again={again} /></Page>;
  const hint = accounting ? 'กดเปิดรอบใหม่ แล้วเลือกโรงงาน พื้นที่ และคนนับ' : 'รอบจะขึ้นที่นี่เมื่อบัญชีสินทรัพย์เปิด';
  const footer = accounting && <Button design="Emphasized" onClick={() => setForm(true)}>เปิดรอบใหม่</Button>;
  return (
    <Page wide error={error} busy={busy} footer={footer}>
      {!data.length ? <Empty title="ยังไม่เคยตรวจนับ" hint={hint} />
        : <Table overflowMode="Popin" onRowClick={e => go(`/rounds/${data[rowOf(e)].roundNo}`)} headerRow={heads(HEADS)}>
          {data.map((r, n) => (
            <TableRow key={r.roundNo} rowKey={r.roundNo} data-n={n} interactive>
              <TableCell><b>{r.roundNo}</b></TableCell>
              <TableCell>{r.plant} {r.plantName}</TableCell>
              <TableCell><ObjectStatus state={tone(r.status)}>{r.status}</ObjectStatus></TableCell>
              <TableCell>{r.expected || '-'}</TableCell>
              <TableCell>{day(r.openedAt)}</TableCell>
              <TableCell>{day(r.closedAt) || '-'}</TableCell>
            </TableRow>
          ))}
        </Table>}
      {form && <RoundForm onClose={() => setForm(false)} onSaved={no => go(`/rounds/${no}`)} />}
    </Page>
  );
}
