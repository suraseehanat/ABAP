// Things that are on their way to this user. Scan what stands in front of you, or choose it from the list.
import { Button, Title } from '@ui5/webcomponents-react';
import { useState } from 'react';
import { say } from '../../../shared/messages.ts';
import { tagFromScan } from '../../../shared/tag.ts';
import type { RequestView } from '../../../shared/types.ts';
import { api } from '../../api.ts';
import type { PageProps } from '../../pages.ts';
import { go } from '../../router.ts';
import { signal } from '../../Scanner.tsx';
import { day, Empty, Page, useLoad, Waiting } from '../../ui.tsx';
import { ReceiveForm } from './ReceiveForm.tsx';
import { RequestCard } from './RequestCard.tsx';
import { TagField } from './TagField.tsx';

export const ReceiptsPage = ({ query }: PageProps) => query.get('no')
  ? <ReceiveForm no={query.get('no')!} tag={query.get('tag')} />       // in the address, so that "back" leads to the list
  : <ReceiptList />;

function ReceiptList() {
  const { data, error, busy, again } = useLoad(() => api.get<RequestView[]>('/requests?box=receive'));
  const [problem, setProblem] = useState('');
  const find = (text: string) => {
    const tag = tagFromScan(text), request = data!.find(r => r.items.some(i => i.tagNo === tag));
    signal(!!request);
    if (request) go(`/receipts?no=${request.requestNo}&tag=${tag}`);
    else setProblem(tag ? `${tag} ${say('request_nothing_to_receive')}` : say('not_ours'));
  };
  if (!data) return <Page error={error}>{error ? <Button onClick={again}>ลองใหม่</Button> : <Waiting />}</Page>;
  if (!data.length) return (
    <Page><Empty title="ไม่มีของรอรับ" hint="เมื่อหัวหน้าแผนกอนุมัติคำขอที่ส่งมาหาคุณ ของจะขึ้นที่นี่" /></Page>
  );
  return (
    <Page error={error || problem} busy={busy}>
      <TagField main onText={find} button="ค้นหา" label="สแกนหรือพิมพ์เลขป้ายของสิ่งที่มาถึง" />
      <Title level="H5">รอคุณรับ {data.length} คำขอ</Title>
      {data.map(r => (
        <RequestCard key={r.requestNo} request={r} to={`/receipts?no=${r.requestNo}`} news={`อนุมัติแล้ว ${day(r.approvedOn)}`} />
      ))}
    </Page>
  );
}
