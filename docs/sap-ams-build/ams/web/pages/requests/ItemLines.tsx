// The items of a request with photo and tag. tags: what was scanned so far, given only while somebody receives them.
import '@ui5/webcomponents-icons/dist/accept.js';
import { Icon, Title } from '@ui5/webcomponents-react';
import type { RequestView } from '../../../shared/types.ts';
import { go } from '../../router.ts';
import { place } from '../../ui.tsx';
import { Photo } from './RequestCard.tsx';

export function ItemLines({ items, tags }: { items: RequestView['items']; tags?: string[] }) {
  return (
    <section className="card lines">
      {items.map(i => (
        <a key={i.itemId} className="request" href={`/items/${i.itemId}`}
          onClick={e => { e.preventDefault(); go(`/items/${i.itemId}`); }}>
          <Photo of={i} size={items.length === 1 ? 'XL' : 'M'} />
          <div>
            <Title level="H5" wrappingType="Normal">{i.name}</Title>
            <small>{i.tagNo ?? 'ไม่มีป้าย'}{items.length > 1 && ` · ${place(i.from)}`}</small>
            {tags && i.tagNo && (tags.includes(i.tagNo)
              ? <span><Icon name="accept" design="Positive" /> ตรวจป้ายแล้ว</span>
              : <span>ยังไม่ได้สแกนป้าย</span>)}
          </div>
        </a>
      ))}
    </section>
  );
}
