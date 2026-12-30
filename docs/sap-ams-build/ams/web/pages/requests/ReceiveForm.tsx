// The last step of a move: compare the thing with the request, give the day it really came, confirm.
import { Button, DatePicker, Label, Text, Title } from '@ui5/webcomponents-react';
import { useEffect, useState } from 'react';
import { say } from '../../../shared/messages.ts';
import { tagFromScan } from '../../../shared/tag.ts';
import type { RequestView } from '../../../shared/types.ts';
import { api, ApiError } from '../../api.ts';
import { go } from '../../router.ts';
import { signal } from '../../Scanner.tsx';
import { Card, day, Page, Strip, useAction, useLoad, Waiting } from '../../ui.tsx';
import { ItemLines } from './ItemLines.tsx';
import { TagField } from './TagField.tsx';
import { fromTo, statusOf } from './words.ts';

const LONG_AGO = 30;                                  // days: after that a wrong month is more likely than a late confirmation
const daysBetween = (from: string, to: string) => (Date.parse(to) - Date.parse(from)) / 86_400_000;

export function ReceiveForm({ no, tag }: { no: string; tag: string | null }) {
  const { data: r, error, again } = useLoad(() => api.get<RequestView>(`/requests/${no}`), [no]);
  const [tags, setTags] = useState(tag ? [tag] : []);
  const [movedOn, setMovedOn] = useState('');
  const [wrongTag, setWrongTag] = useState('');
  const [lastMove, setLastMove] = useState('');       // the server knows a newer move than the day given here
  const { busy, error: failed, run } = useAction();
  useEffect(() => { if (failed) scrollTo(0, 0); }, [failed]);    // the button is at the bottom, the message at the top
  if (!r) return <Page error={error}>{error ? <Button onClick={again}>ลองใหม่</Button> : <Waiting />}</Page>;
  if (!r.mayConfirm) return (
    <Page footer={<Button onClick={() => go(`/requests/${no}`)}>ดูคำขอ</Button>}>
      <Card title={`${r.type} ${r.requestNo}`} rows={[['สถานะ', statusOf(r)], ['ตอนนี้', r.waitingFor ?? undefined]]} />
    </Page>
  );

  const came = movedOn || r.today, open = r.items.filter(i => i.tagNo && !tags.includes(i.tagNo));
  // the new holder proves with the label that the thing is in the own hands, a keeper may know it without
  const complete = !r.to.holderNo || !open.length;
  const read = (text: string) => {
    const found = tagFromScan(text), mine = r.items.some(i => i.tagNo === found);
    signal(mine);
    setWrongTag(mine ? '' : found ?? text);
    if (mine) setTags(t => [...t, found!]);
  };
  const confirm = (late: boolean) => run(async () => {
    try { await api.post(`/requests/${no}/confirm`, { movedOn: came, late }); }
    catch (e) {
      if (e instanceof ApiError && e.code === 'request_before_last_move') return setLastMove(e.detail.lastMove);   // asked below
      throw e;
    }
    go(`/requests/${no}`, true);
  });
  return (
    <Page error={failed} busy={busy} footer={
      <Button design="Emphasized" disabled={busy || !complete} onClick={() => confirm(false)}>
        {busy ? 'กำลังบันทึก' : 'ยืนยันรับของ'}
      </Button>
    }>
      {wrongTag && <Strip design="Negative">{wrongTag} {say('request_wrong_item')}</Strip>}
      <ItemLines items={r.items} tags={tags} />
      {open.length > 0 && <TagField main={!complete} onText={read} button="ตรวจ"
        label={complete ? 'สแกนเทียบกับป้าย ถ้าของอยู่ตรงหน้า' : 'สแกนหรือพิมพ์เลขป้ายของสิ่งที่ได้รับ'} />}
      <Card rows={[...fromTo(r), ['คำขอ', `${r.type} ${r.requestNo}`], ['เหตุผล', r.reason]]} />
      <section className="card asking">
        <Title level="H5">วันที่ของมาถึงจริง</Title>
        <Label for="came">วันนี้คือ {day(r.today)} ถ้ามาถึงก่อนหน้านี้ ให้แก้</Label>
        <DatePicker id="came" value={came} maxDate={r.today} valueFormat="yyyy-MM-dd" displayFormat="dd.MM.yyyy"
          primaryCalendarType="Gregorian" onChange={e => { setMovedOn(e.detail.value); setLastMove(''); }} />
        {daysBetween(came, r.today) > LONG_AGO && <Strip design="Critical">
          เกิน {LONG_AGO} วันแล้ว ตรวจวันที่อีกครั้งก่อนยืนยัน
        </Strip>}
        {lastMove && <Strip design="Critical">
          ย้ายครั้งล่าสุดวันที่ {day(lastMove)} ถ้าวันที่ {day(came)} ถูกแล้ว บันทึกย้อนหลังได้{' '}
          ที่ตั้งปัจจุบันจะไม่เปลี่ยน และ AMS ไม่ส่งเข้า SAP
        </Strip>}
        {lastMove && <Button disabled={busy} onClick={() => confirm(true)}>บันทึกย้อนหลัง</Button>}
        <Text>ของไม่ครบหรือไม่ตรง อย่าเพิ่งยืนยัน ให้แจ้ง{r.requestedName}</Text>
      </section>
    </Page>
  );
}
