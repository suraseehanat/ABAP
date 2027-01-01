// One request in a list: the photo, what, from where to where, and one line of news.
import '@ui5/webcomponents-icons/dist/product.js';
import { Avatar, ObjectStatus, Title } from '@ui5/webcomponents-react';
import type { RequestView } from '../../../shared/types.ts';
import { go } from '../../router.ts';
import { statusOf, toneOf, way, what } from './words.ts';

/** The newest photo of an item, or the same sign as on the page of the item while nobody has taken one. */
export const Photo = ({ of, size = 'M' }: { of: { name: string; photo: number | null }; size?: 'M' | 'XL' }) => (
  <Avatar shape="Square" size={size} icon="product" className="photo">
    {of.photo && <img src={`/api/files/${of.photo}`} alt={`รูปของ ${of.name}`} />}
  </Avatar>
);

export const RequestCard = ({ request: r, to, news }: { request: RequestView; to: string; news: string }) => (
  <a className="card request" href={to} onClick={e => { e.preventDefault(); go(to); }}>
    <Photo of={r.items[0]} />
    <div>
      <Title wrappingType="Normal">{what(r)}</Title>
      <span>{way(r)}</span>
      <small>{news}</small>
      <span className="line">
        <small>{r.type} {r.requestNo}</small>
        <ObjectStatus state={toneOf(r)}>{statusOf(r)}</ObjectStatus>
      </span>
    </div>
  </a>
);
