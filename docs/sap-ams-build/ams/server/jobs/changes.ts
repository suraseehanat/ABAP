// Turns two readings of one asset into what has happened, in the words of the asset accounting handbook.
import type { EventKind } from '../../shared/types.ts';
import { HEAD, type CopyRow } from './copy.ts';

export interface Change {
  company_code: string; asset_no: string; sub_no: string; kind: EventKind; field: string | null;
  old_value: string | null; new_value: string | null; event_date: string | null; amount: string | null;
}
const KIND: Record<string, EventKind> = {
  cost_center: 'cost center เปลี่ยน', holder_no: 'ผู้ถือครองเปลี่ยน',
  plant: 'ที่ตั้งเปลี่ยน', location: 'ที่ตั้งเปลี่ยน', room: 'ที่ตั้งเปลี่ยน',
};
const OTHER = 'ข้อมูลอื่นเปลี่ยน';
const words = (v: unknown) => v == null ? null : String(v);

function change(was: CopyRow, is: CopyRow, kind: EventKind, field: string | null, more: Partial<Change> = {}): Change {
  return {
    company_code: is.company_code, asset_no: is.asset_no, sub_no: is.sub_no, kind, field, event_date: null, amount: null,
    old_value: field && words(was[field]), new_value: field && words(is[field]), ...more,
  };
}
export const lost = (was: CopyRow) => change(was, was, 'หาไม่เจอใน SAP', null, { amount: was.apc });

/** One line for each thing that happened. was is undefined when AMS sees the asset for the first time. */
export function changes(was: CopyRow | undefined, is: CopyRow): Change[] {
  if (!was) return [change(is, is, 'ทะเบียนใหม่', null,
    { new_value: is.orig_asset, event_date: is.first_acq_date, amount: is.apc })];
  const main = lifeOf(was, is), found = main ? [main] : [];
  for (const f of HEAD)
    if (was[f] !== is[f] && !(main && LIFE.includes(f))) found.push(change(was, is, KIND[f] ?? OTHER, f));
  // a new plan alone is worth a line, but not on 1 January, when every plan moves on by a year
  if (!found.length && was.nbv !== is.nbv && was.value_date === is.value_date)
    found.push(change(was, is, OTHER, 'nbv', { amount: is.apc }));
  return found;
}

const LIFE = ['deactivation_date', 'first_acq_date', 'quantity'];
const nothing = (amount: string) => Number(amount) === 0;
/** Buying, retiring and their reversals move several fields
 *  at once. The first line that fits explains them all. */
function lifeOf(was: CopyRow, is: CopyRow): Change | null {
  const tell = (kind: EventKind, field: string, more: Partial<Change> = {}) =>
    change(was, is, kind, field, { amount: is.apc, ...more });
  if (!was.deactivation_date && is.deactivation_date)
    // now they are zero
    return tell('ตัดออก', 'deactivation_date', { event_date: is.deactivation_date, amount: was.apc });
  if (was.deactivation_date && !is.deactivation_date)
    // no costs: only the date was deleted
    return tell(nothing(is.apc) ? OTHER : 'กลับรายการตัดออก', 'deactivation_date');
  if (!was.first_acq_date && is.first_acq_date) return tell('มีมูลค่า', 'first_acq_date', { event_date: is.first_acq_date });
  if (!nothing(was.apc) && nothing(is.apc)) return tell('กลับรายการซื้อ', 'apc', { amount: was.apc });
  if (was.quantity !== is.quantity) return tell('จำนวนเปลี่ยน', 'quantity');
  if (was.apc !== is.apc) return tell('ราคาทุนเปลี่ยน', 'apc');
  return null;
}
