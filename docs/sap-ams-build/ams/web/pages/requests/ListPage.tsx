// All requests this user may see. What still waits for somebody stands on top and says for whom.
import { Button, SegmentedButton, SegmentedButtonItem } from '@ui5/webcomponents-react';
import type { RequestView } from '../../../shared/types.ts';
import { api } from '../../api.ts';
import type { PageProps } from '../../pages.ts';
import { go } from '../../router.ts';
import { day, Empty, Page, useLoad, Waiting } from '../../ui.tsx';
import { mayAskFor } from './asking.ts';
import { RequestCard } from './RequestCard.tsx';

/** Whom it waits for, or when it ended and why. */
function news(r: RequestView) {
  const end = r.steps.findLast(s => s.at);
  return r.waitingFor ?? [day(end?.at), end?.note].filter(Boolean).join(' ');
}

export function ListPage({ user, query }: PageProps) {
  const asker = mayAskFor(user).length > 0, box = asker ? query.get('box') ?? 'mine' : 'all';
  const { data, error, busy, again } = useLoad(() => api.get<RequestView[]>(`/requests?box=${box}`), [box]);
  const sorted = data && [...data.filter(r => r.waitingFor), ...data.filter(r => !r.waitingFor)];
  return (
    <Page error={error} busy={busy} footer={
      asker && <Button design="Emphasized" onClick={() => go('/requests/new')}>เปิดคำขอ</Button>
    }>
      {asker && (
        <SegmentedButton accessibleName="แสดงคำขอ"
          onSelectionChange={e => go(`/requests?box=${e.detail.selectedItems[0].dataset.box}`, true)}>
          <SegmentedButtonItem data-box="mine" selected={box === 'mine'}>ที่ฉันขอ</SegmentedButtonItem>
          <SegmentedButtonItem data-box="all" selected={box === 'all'}>ทั้งหมด</SegmentedButtonItem>
        </SegmentedButton>
      )}
      {!data && !error && <Waiting />}
      {error && <Button onClick={again}>ลองใหม่</Button>}
      {data?.length === 0 && (box === 'mine'
        ? <Empty title="คุณยังไม่มีคำขอ" hint="ถ้าจะย้าย ส่งมอบ หรือตัดของออก กด เปิดคำขอ" />
        : <Empty title="ยังไม่มีคำขอ" hint="คำขอของพื้นที่หรือแผนกที่คุณดูแลจะขึ้นที่นี่" />)}
      {sorted?.map(r => <RequestCard key={r.requestNo} request={r} to={`/requests/${r.requestNo}`} news={news(r)} />)}
    </Page>
  );
}
