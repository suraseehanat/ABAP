// A new room. The dialog compares while somebody is typing, so that W01 does not come into being beside W-01.
import { Button, Dialog, Input, Label } from '@ui5/webcomponents-react';
import { useState } from 'react';
import { ROOM_LENGTH, roomName, roomSound } from '../../../shared/room.ts';
import type { LocationCode, Room } from '../../../shared/types.ts';
import { api } from '../../api.ts';
import { Strip, useAction } from '../../ui.tsx';

export function RoomDialog({ place, rooms, onClose, onDone }: {
  place: LocationCode; rooms: Room[]; onClose: () => void; onDone: () => void;
}) {
  const [typed, setTyped] = useState('');
  const { busy, error, run } = useAction();
  const room = roomName(typed), there = rooms.some(r => r.room === room);
  const similar = !there && room ? rooms.find(r => roomSound(r.room) === roomSound(room)) : undefined;
  const save = () => run(async () => {
    await api.post('/rooms', { plant: place.plant, location: place.location, room, sure: !!similar });
    onDone();
  });
  return (
    <Dialog open headerText={`เพิ่มห้องใน ${place.location}`} onClose={onClose} footer={
      <div className="ask-buttons">
        <Button onClick={onClose}>ยกเลิก</Button>
        <Button design="Emphasized" disabled={busy || !room || there} onClick={save}>
          {similar ? 'คนละห้อง เพิ่มเลย' : 'เพิ่มห้อง'}
        </Button>
      </div>}>
      <div className="sync-amounts">
        {error && <Strip design="Negative">{error}</Strip>}
        <Label for="room">ชื่อห้อง ไม่เกิน {ROOM_LENGTH} ตัวอักษร</Label>
        <Input id="room" value={typed} maxlength={ROOM_LENGTH} placeholder="W-03" onInput={e => setTyped(e.target.value)} />
        <p className="sync-text">
          {rooms.length ? `ห้องที่มีแล้ว ${rooms.map(r => r.room).join(', ')}` : 'ที่ตั้งนี้ยังไม่มีห้อง'}
        </p>
        {there && <Strip>มีห้อง {room} อยู่แล้ว ไม่ต้องเพิ่มอีก</Strip>}
        {similar && <Strip design="Critical">
          ชื่อคล้ายกับ {similar.room} ที่มีอยู่แล้ว ถ้าเป็นห้องเดียวกัน กดยกเลิกแล้วใช้ {similar.room}
        </Strip>}
      </div>
    </Dialog>
  );
}
