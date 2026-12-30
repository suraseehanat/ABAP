// One item of the request that is being written: what is fixed to it can come along, and what stands in the way is said now.
import '@ui5/webcomponents-icons/dist/decline.js';
import { Button, CheckBox, Link, Title } from '@ui5/webcomponents-react';
import { say } from '../../../shared/messages.ts';
import type { Asking, AskItem } from '../../../shared/types.ts';
import { go } from '../../router.ts';
import { place, Strip } from '../../ui.tsx';
import type { Chosen } from './asking.ts';

interface Props { chosen: Chosen; type: Asking; stay: string[]; onStay: (ids: string[]) => void; onRemove: () => void }

export const ChosenItem = ({ chosen: { main, parts }, type, stay, onStay, onRemove }: Props) => (
  <section className="card chosen">
    <div>
      <Title level="H5" wrappingType="Normal">{main.item.name}</Title>
      <small>{main.item.tagNo ?? 'ไม่มีป้าย'} · {place(main.at)}{main.at.holderNo && ` · ผู้ถือ ${main.at.holderNo}`}</small>
    </div>
    <Button icon="decline" design="Transparent" tooltip={`เอา ${main.item.name} ออก`} onClick={onRemove} />
    <Problem of={main} type={type} />
    {parts.map(p => {
      const id = p.item.itemId, stays = stay.includes(id);
      return (
        <div key={id} className="part">
          <CheckBox checked={!stays} wrappingType="Normal" text={`${p.item.name} ${p.item.tagNo ?? ''} ติดอยู่กับชิ้นนี้ ไปด้วยกัน`}
            onChange={() => onStay(stays ? stay.filter(x => x !== id) : [...stay, id])} />
          {!stays && <Problem of={p} type={type} />}
        </div>
      );
    })}
  </section>
);

const Problem = ({ of, type }: { of: AskItem; type: Asking }) => of.obstacles[type] ? (
  <Strip design="Negative">
    {say(of.obstacles[type])}{' '}
    {of.openRequest && <Link onClick={() => go(`/requests/${of.openRequest}`)}>ดู {of.openRequest}</Link>}
  </Strip>
) : null;
