// The doors to the labels. What is allowed inside an area is decided in labels.ts.
import type { Role } from '../../shared/types.ts';
import { need, type Route } from '../http.ts';
import { closeTag, findLabels, printTags, qrOf, reprintTag, reserveTags } from '../labels.ts';

const KEEPER: Role[] = ['ผู้ดูแลพื้นที่'], BOTH: Role[] = ['ผู้ดูแลพื้นที่', 'บัญชีสินทรัพย์'];

export const routes: Route[] = [
  { method: 'GET', path: '/api/labels', who: BOTH, run: c =>
    findLabels(c.db, c.user, c.query.get('state') ?? 'all', c.query.get('q') ?? '') },

  { method: 'POST', path: '/api/labels/reserve', who: BOTH, run: async c => ({ tags: await reserveTags(c.db, c.user, c.body) }) },

  { method: 'POST', path: '/api/labels/print', who: KEEPER, run: async c => {
    const { tags, reason } = c.body;
    need(Array.isArray(tags) && tags.every(t => typeof t === 'string'), 400, 'label_none');
    if (reason === 'ใบแรก') return { copies: await printTags(c.db, c.user, tags, reason) };
    need(tags.length === 1, 400, 'label_none');       // each second copy needs its own proof
    return { copies: await reprintTag(c.db, c.user, tags[0], c.body) };
  } },

  { method: 'POST', path: '/api/labels/:tag/close', who: BOTH, run: c => closeTag(c.db, c.user, c.params.tag, c.body.reason) },

  { method: 'GET', path: '/api/labels/:tag/qr', who: 'login', run: async c => {
    need(await c.db.one('select 1 from ams_tag where tag_no = $1', [c.params.tag]), 404, 'tag_unknown');
    c.res.writeHead(200, { 'content-type': 'image/svg+xml', 'cache-control': 'private, max-age=3600' });
    c.res.end(await qrOf(c.params.tag));
  } },
];
