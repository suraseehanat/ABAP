// Asking for a move, a handover or a retirement: which items, where to, why. The page only collects, the server decides.
import {
  Button, DatePicker, Label, Option, SegmentedButton, SegmentedButtonItem, Select, TextArea,
} from '@ui5/webcomponents-react';
import { useEffect, useState } from 'react';
import { RETIRE_CAUSES, type Asking, type Places, type RequestView } from '../../../shared/types.ts';
import { api, ApiError } from '../../api.ts';
import type { PageProps } from '../../pages.ts';
import { go } from '../../router.ts';
import { Page, useAction, useLoad, Waiting } from '../../ui.tsx';
import { AddItem } from './AddItem.tsx';
import { addTo, lookUp, mayAskFor, type Chosen } from './asking.ts';
import { ChosenItem } from './ChosenItem.tsx';
import { Destination, NO_ROOM, type Target } from './Destination.tsx';

export function NewPage({ user, query }: PageProps) {
  const types = mayAskFor(user);
  const [type, setType] = useState<Asking>(types.find(t => t === query.get('type')) ?? types[0]);
  const [chosen, setChosen] = useState<Chosen[]>([]);
  const [stay, setStay] = useState<string[]>([]);     // parts of a machine that do not come along
  const [target, setTarget] = useState<Target>({ person: null, toArea: false });
  const [cause, setCause] = useState('');
  const [reason, setReason] = useState('');
  const [plannedOn, setPlannedOn] = useState('');
  const places = useLoad(() => api.get<Places>('/places'));
  const { busy, error, run } = useAction();

  const add = (c: Chosen) => {
    setChosen(all => addTo(all, c));
    setStay(ids => ids.filter(id => id !== c.main.item.itemId));
  };
  const start = async (id: string) => {
    const { chosen } = await lookUp(id);
    if (!chosen) throw new ApiError('item_not_found');
    add(chosen);
  };
  const first = query.get('item');                    // the page of an item leads here with its number
  useEffect(() => { if (first) run(() => start(first)); }, [first]);

  const retire = type === 'ตัดออก', here = chosen[0]?.main.at;
  const location = target.location ?? (type === 'ส่งมอบ' && !target.toArea ? '' : here?.location ?? '');
  const near = places.data?.locations.filter(l => l.plant === here?.plant) ?? [];
  const rooms = near.find(l => l.location === location)?.rooms;
  const send = () => run(async () => {
    if (retire && !cause) throw new ApiError('request_cause');
    // a move must not take the room away in silence, also not when the rooms could not be loaded
    if (!retire && location && !target.room && rooms?.length !== 0) throw new ApiError('request_room');
    const request = await api.post<RequestView>('/requests', {
      type, plannedOn, reason: retire ? `${cause} ${reason}` : reason,
      itemIds: chosen.flatMap(c => [c.main, ...c.parts]).map(i => i.item.itemId).filter(id => !stay.includes(id)),
      to: { location, room: target.room === NO_ROOM ? null : target.room,
        holderNo: target.toArea ? null : target.person?.employeeNo },
    });
    go(`/requests/${request.requestNo}`, true);       // "back" must not open the empty form again
  });
  return (
    <Page error={error} busy={busy} footer={
      <Button design="Emphasized" disabled={busy} onClick={send}>{busy ? 'กำลังส่ง' : 'ส่งคำขอ'}</Button>
    }>
      {types.length > 1 && (
        <SegmentedButton accessibleName="ประเภทคำขอ"
          onSelectionChange={e => setType(e.detail.selectedItems[0].dataset.type as Asking)}>
          {types.map(t => <SegmentedButtonItem key={t} data-type={t} selected={t === type}>{t}</SegmentedButtonItem>)}
        </SegmentedButton>
      )}
      {chosen.map(c => (
        <ChosenItem key={c.main.item.itemId} chosen={c} type={type} stay={stay} onStay={setStay}
          onRemove={() => setChosen(chosen.filter(x => x !== c))} />
      ))}
      <AddItem first={!chosen.length} onAdd={add} />
      {!retire && here && (places.data
        ? <Destination type={type} places={near} rooms={rooms ?? []} location={location} target={target} onChange={setTarget} />
        : <Waiting error={places.error} again={places.again} />)}
      <section className="card asking">
        {retire && <><Label for="cause" required>เหตุที่ตัดออก</Label>
          <Select id="cause" value={cause} onChange={e => setCause(e.target.value!)}>
            <Option value="">เลือกเหตุ</Option>
            {RETIRE_CAUSES.map(c => <Option key={c} value={c}>{c}</Option>)}
          </Select></>}
        <Label for="reason" required={!retire}>{retire ? 'รายละเอียด' : 'เหตุผล'}</Label>
        <TextArea id="reason" rows={3} maxlength={retire ? 190 : 200} value={reason} onInput={e => setReason(e.target.value)} />
        {!retire && <><Label for="planned">วันที่ขอให้{type === 'ส่งมอบ' ? 'ส่งมอบ' : 'ย้าย'} ไม่ใส่ก็ได้</Label>
          <DatePicker id="planned" value={plannedOn} valueFormat="yyyy-MM-dd" displayFormat="dd.MM.yyyy"
            primaryCalendarType="Gregorian" placeholder="31.12.2027" onChange={e => setPlannedOn(e.detail.value)} /></>}
      </section>
    </Page>
  );
}
