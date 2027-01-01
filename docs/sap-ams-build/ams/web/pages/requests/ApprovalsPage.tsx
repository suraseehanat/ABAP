// What waits for the head of a department. The decision itself is made on the page of the request, with everything in view.
import type { RequestView } from '../../../shared/types.ts';
import { api } from '../../api.ts';
import type { PageProps } from '../../pages.ts';
import { day, Empty, Page, useLoad, Waiting } from '../../ui.tsx';
import { RequestCard } from './RequestCard.tsx';

export function ApprovalsPage(_: PageProps) {
  const { data, error, busy, again } = useLoad(() => api.get<RequestView[]>('/requests?box=approve'));
  return (
    <Page error={data && error} busy={busy}>
      {!data && <Waiting error={error} again={again} />}
      {data?.length === 0 && <Empty title="ไม่มีคำขอรออนุมัติ" hint="คำขอของแผนกคุณจะขึ้นที่นี่" />}
      {data?.map(r => (
        <RequestCard key={r.requestNo} request={r} to={`/requests/${r.requestNo}`}
          news={`${r.requestedName} ขอเมื่อ ${day(r.requestedOn)}`} />
      ))}
    </Page>
  );
}
