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

export function AddItem({ first, onAdd }: { first: boolean; onAdd: (chosen: Chosen) => void }) {
  const [hits, setHits] = useState<AskItem[]>([]);
  const [problem, setProblem] = useState('');
  const { busy, error, run } = useAction();
  const find = (text: string) => run(async () => {
    const tag = tagFromScan(text), { chosen, suggestions } = await lookUp(tag ?? text);
    if (tag) signal(!!chosen);
    if (chosen) onAdd(chosen);
    setHits(suggestions);
    const none = tag ? `${tag} ${say('tag_unknown')}` : `ไม่พบ "${text}" ในของที่คุณดูแลหรือถืออยู่`;
    setProblem(chosen || suggestions.length ? '' : none);
  });
  return (
    <section className="card">
      <TagField main={first} onText={find} busy={busy} button="ค้นหา"
        label={first ? 'ของชิ้นไหน สแกนป้าย หรือพิมพ์ชื่อหรือเลขป้าย' : 'เพิ่มชิ้นอื่นในคำขอเดียวกัน'} />
      {(error || problem) && <Strip design="Negative">{error || problem}</Strip>}
      {hits.length > 0 && <Label>แตะชิ้นที่ต้องการ</Label>}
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
