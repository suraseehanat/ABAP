// Puts items into the request: scan one after the other, or search by name.
import { Label, List, ListItemStandard } from '@ui5/webcomponents-react';
import { useState } from 'react';
import { say } from '../../../shared/messages.ts';
import { tagFromScan } from '../../../shared/tag.ts';
import type { AskItem } from '../../../shared/types.ts';
import { signal } from '../../Scanner.tsx';
import { place, Strip, useAction } from '../../ui.tsx';
import { lookUp, type Chosen } from './asking.ts';
import { TagField } from './TagField.tsx';

const MOST = 20;                                      // the server sends no more hits than this

export function AddItem({ first, onAdd }: { first: boolean; onAdd: (chosen: Chosen) => void }) {
  const [hits, setHits] = useState<AskItem[]>([]);
  const [problem, setProblem] = useState('');
  const { busy, error, run } = useAction();
  async function look(text: string) {
    const tag = tagFromScan(text), { chosen, suggestions } = await lookUp(tag ?? text);
    if (tag) signal(!!chosen);
    if (chosen) onAdd(chosen);
    setHits(suggestions);
    const none = tag ? `${tag} ${say('tag_unknown')}` : `ไม่พบ "${text}" ในของที่คุณดูแลหรือถืออยู่`;
    setProblem(chosen || suggestions.length ? '' : none);
    return !!chosen;
  }
  /** False while nothing is chosen: then the text stays in the field, to be made longer. */
  const find = async (text: string) => {
    let done = false;
    await run(async () => { done = await look(text); });
    return done;
  };
  return (
    <section className="card">
      <TagField main={first} onText={find} busy={busy} button="ค้นหา"
        label={first ? 'ของชิ้นไหน สแกนป้าย หรือพิมพ์ชื่อหรือเลขป้าย' : 'เพิ่มชิ้นอื่นในคำขอเดียวกัน'} />
      {(error || problem) && <Strip design="Negative">{error || problem}</Strip>}
      {hits.length > 0 && <Label wrappingType="Normal">
        แตะชิ้นที่ต้องการ
        {hits.length === MOST && ` แสดงแค่ ${MOST} ชิ้นแรก ถ้าไม่มีชิ้นที่หา พิมพ์ชื่อให้ยาวขึ้นหรือพิมพ์เลขป้าย`}
      </Label>}
      {hits.length > 0 && (
        <List accessibleName="ผลการค้นหา" onItemClick={e => find((e.detail.item as HTMLElement).dataset.id!)}>
          {hits.map(h => (
            <ListItemStandard key={h.item.itemId} data-id={h.item.itemId} wrappingType="Normal"
              text={h.item.name} description={`${h.item.tagNo ?? 'ไม่มีป้าย'} · ${place(h.at)}`} />
          ))}
        </List>
      )}
    </section>
  );
}
