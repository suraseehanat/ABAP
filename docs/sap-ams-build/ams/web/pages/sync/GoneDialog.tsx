// Too much was missing in SAP at once, so AMS stopped. Here somebody says that it is really gone.
import { Button, Dialog } from '@ui5/webcomponents-react';
import type { ReactNode } from 'react';

interface Props {
  title: string; names: string[]; children: ReactNode;
  onOk: (names: string[]) => void; onClose: () => void;
}
/** names: exactly these are confirmed. When one more is missing in the next run, it stops again. */
export const GoneDialog = ({ title, names, children, onOk, onClose }: Props) => (
  <Dialog open headerText={title} onClose={onClose} footer={
    <div className="ask-buttons">
      <Button onClick={onClose}>ยังไม่แน่ใจ</Button>
      <Button design="Emphasized" onClick={() => onOk(names)}>ลบจริง อ่านต่อ</Button>
    </div>}>
    <p className="sync-text sync-names">{names.join(', ')}</p>
    <p className="sync-text">{children}</p>
  </Dialog>
);
