// Two decisions that end a request, so the user is asked once more.
import { Bar, Button, Dialog, Label, Text, TextArea } from '@ui5/webcomponents-react';
import { useState } from 'react';

export function RejectDialog({ onClose, onReject }: { onClose: () => void; onReject: (reason: string) => void }) {
  const [reason, setReason] = useState('');
  return (
    <Dialog open headerText="ไม่อนุมัติคำขอ" onClose={onClose} footer={<Bar design="Footer" endContent={<>
      <Button onClick={onClose}>กลับ</Button>
      <Button design="Negative" disabled={!reason.trim()} onClick={() => onReject(reason)}>ไม่อนุมัติ</Button>
    </>} />}>
      <div className="asking">
        <Label for="why" required>เหตุผล ผู้ขอจะเห็นข้อความนี้</Label>
        <TextArea id="why" rows={4} maxlength={200} value={reason} onInput={e => setReason(e.target.value)} />
      </div>
    </Dialog>
  );
}

export const CancelDialog = ({ no, onClose, onCancel }: { no: string; onClose: () => void; onCancel: () => void }) => (
  <Dialog open headerText={`ยกเลิก ${no}`} onClose={onClose} footer={<Bar design="Footer" endContent={<>
    <Button onClick={onClose}>กลับ</Button>
    <Button design="Negative" onClick={onCancel}>ยกเลิกคำขอ</Button>
  </>} />}>
    <div className="asking"><Text>ยกเลิกแล้วเปิดกลับไม่ได้ ถ้ายังต้องการย้ายหรือตัดออก ต้องเปิดคำขอใหม่</Text></div>
  </Dialog>
);
