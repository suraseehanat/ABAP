// One request for everybody who has to do with it. The buttons at the bottom are what this user can do now.
import { Button, ObjectStatus, Title } from '@ui5/webcomponents-react';
import { useState } from 'react';
import type { RequestView, RetireNumber } from '../../../shared/types.ts';
import { api } from '../../api.ts';
import type { PageProps } from '../../pages.ts';
import { go } from '../../router.ts';
import { assetNo, Card, day, money, Page, short, useAction, useLoad, Waiting } from '../../ui.tsx';
import { CancelDialog, RejectDialog } from './dialogs.tsx';
import { ItemLines } from './ItemLines.tsx';
import { PostForm } from './PostForm.tsx';
import { StepPath } from './StepPath.tsx';
import { fromTo, statusOf, toneOf } from './words.ts';

export function DetailPage({ params }: PageProps) {
  const { data: r, error, busy, again, put } = useLoad(() => api.get<RequestView>(`/requests/${params.no}`));
  const action = useAction();
  const [question, setQuestion] = useState<'reject' | 'cancel' | null>(null);
  if (!r) return <Page><Waiting error={error} again={again} /></Page>;

  const close = () => setQuestion(null);
  const act = async (step: string, body = {}) => {
    close();
    const ok = await action.run(async () => put(await api.post<RequestView>(`/requests/${r.requestNo}/${step}`, body)));
    if (!ok) again();                                 // somebody may have been faster: show what the request looks like now
    scrollTo(0, 0);
  };
  const buttons = (r.mayCancel || r.mayApprove || r.mayConfirm) && (
    <>
      {r.mayCancel && <Button design="Transparent" disabled={action.busy} onClick={() => setQuestion('cancel')}>
        ยกเลิกคำขอ</Button>}
      {r.mayApprove && <Button disabled={action.busy} onClick={() => setQuestion('reject')}>ไม่อนุมัติ</Button>}
      {r.mayApprove && <Button design="Emphasized" disabled={action.busy} onClick={() => act('approve')}>
        {action.busy ? 'กำลังบันทึก' : 'อนุมัติ'}</Button>}
      {r.mayConfirm && <Button design="Emphasized" onClick={() => go(`/receipts?no=${r.requestNo}`)}>รับของ</Button>}
    </>
  );
  return (
    <Page error={action.error || error} busy={busy} footer={buttons}>
      <header className="card request-head">
        <Title size="H4">{r.type} <span className="unbroken">{r.requestNo}</span></Title>
        <ObjectStatus state={toneOf(r)} showDefaultIcon>{statusOf(r)}</ObjectStatus>
        {r.waitingFor && <span>{r.waitingFor}</span>}
      </header>
      <ItemLines items={r.items} />
      <Facts request={r} />
      {r.mayPost && <PostForm request={r} busy={action.busy} onPost={body => act('post', body)} />}
      <StepPath steps={r.steps} />
      {question === 'reject' && <RejectDialog onClose={close} onReject={reason => act('reject', { reason })} />}
      {question === 'cancel' && <CancelDialog no={r.requestNo} onClose={close} onCancel={() => act('cancel')} />}
    </Page>
  );
}

function Facts({ request: r }: { request: RequestView }) {
  return (
    <Card rows={[
      ...fromTo(r),
      [`วันที่ขอให้${r.type === 'ส่งมอบ' ? 'ส่งมอบ' : 'ย้าย'}`, r.plannedOn && !r.movedOn ? day(r.plannedOn) : undefined],
      ['ย้ายจริง', r.movedOn ? day(r.movedOn) : undefined],
      ['เหตุผล', r.reason], ['ผู้ขอ', r.requestedName],
      ...r.numbers.map((n): [string, string] => [`SAP ${assetNo(n)}`, inWords(n)]),
      ['ตัดออกวันที่', r.posting ? day(r.posting.effectiveOn) : undefined],
      ['เอกสาร SAP', r.posting ? short(r.posting.sapDocNo) : undefined],
    ]} />
  );
}
/** Five of fifty chairs: the amount stands for the whole number, not for the five. */
function inWords(n: RetireNumber) {
  const pieces = Number(n.quantity) > 1 ? `${n.items} จาก ${Number(n.quantity)} ชิ้น` : `${n.items} ชิ้น`;
  return n.apc ? `${pieces} ราคาทุนทั้งทะเบียน ${money(n.apc)} บาท` : pieces;
}
