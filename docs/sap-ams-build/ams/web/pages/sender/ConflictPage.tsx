// One difference, on the phone in front of the thing: what both systems say, look, then decide by what was seen.
import { Button, ObjectStatus, Title } from '@ui5/webcomponents-react';
import { useEffect, useState } from 'react';
import type { ConflictCase, Seen } from '../../../shared/types.ts';
import { api } from '../../api.ts';
import { signal } from '../../Scanner.tsx';
import { assetNo, Back, day, Page, Strip, time, useAction } from '../../ui.tsx';
import { GoLink } from '../items/GoLink.tsx';
import { nextOf, stateOf, toneOf, valueText, WORDS } from './differ.ts';
import { Evidence } from './Evidence.tsx';
import { Look, Paper, type Side } from './Look.tsx';

type Props = { conflict: ConflictCase; error?: string; again: () => Promise<void> };
export function ConflictPage({ conflict: c, error, again }: Props) {
  const [lookAgain, setLookAgain] = useState(false);
  const [paper, setPaper] = useState<Side | null>(null);         // who holds a thing is chosen, there is nothing to scan
  const action = useAction();
  useEffect(() => { if (action.error) scrollTo(0, 0); }, [action.error]);     // the message stands at the top of the page

  const send = (step: string, body: object) => action.run(async () => {
    await api.post(`/conflicts/${c.conflictId}/${step}`, body);
    setLookAgain(false);
    await again();
    scrollTo(0, 0);
  });
  const see = async (seen: Seen) => signal(await send('see', seen));
  const asking = c.mine && !c.decision && c.status !== 'ปิดแล้ว' && !c.equal;
  const onPaper = c.about === 'ผู้ถือครอง', looking = asking && !onPaper && (!c.seen || lookAgain);
  const right = !asking || looking ? null : onPaper ? paper : c.fits;
  return (
    <Page error={action.error || error} busy={action.busy} footer={<>
      <Back to="/conflicts" />
      {right && <Button design="Emphasized" disabled={action.busy}
        onClick={() => send('decide', { decision: `${right} ถูก` })}>
        {right === 'AMS' ? 'AMS ถูก ส่งเข้า SAP' : WORDS[c.about].correct}
      </Button>}
    </>}>
      <header className="card differ-head">
        <Title level="H3" size="H4" wrappingType="Normal">{c.itemName}</Title>
        <ObjectStatus state={toneOf(c)} showDefaultIcon>{stateOf(c)}</ObjectStatus>
        <small>{[c.tagNo ?? 'ไม่มีป้าย', c.asset && `SAP ${assetNo(c.asset)}`].filter(Boolean).join(' · ')}</small>
      </header>
      {nextOf(c) && <Strip>{nextOf(c)}</Strip>}
      <Both conflict={c} />
      {looking && <Look conflict={c} busy={action.busy} onSeen={see} />}
      {!looking && c.seen && <Evidence conflict={c} asking={asking} onAgain={() => setLookAgain(true)} onPhoto={again} />}
      {asking && onPaper && <Paper conflict={c} chosen={paper} onChoose={setPaper} />}
    </Page>
  );
}

/** What each side says, and how it came to say so. */
const Both = ({ conflict: c }: { conflict: ConflictCase }) => (
  <section className="card differ-both">
    <Title level="H5">{WORDS[c.about].question}</Title>
    <dl>
      <dt>AMS</dt>
      <dd>
        <b>{valueText(c, c.ams)}</b>
        {c.amsSince && <small>
          ตั้งแต่ {day(c.amsSince)} {c.requestNo && <>ตามคำขอ <GoLink to={`/requests/${c.requestNo}`}>{c.requestNo}</GoLink></>}
        </small>}
      </dd>
      <dt>SAP</dt>
      <dd>
        <b>{valueText(c, c.sap)}</b>
        {c.sapBefore && <small>มีคนแก้ใน SAP เดิมเป็น {valueText(c, c.sapBefore)}</small>}
        <small>พบเมื่อ {time(c.foundAt)}</small>
      </dd>
    </dl>
  </section>
);
