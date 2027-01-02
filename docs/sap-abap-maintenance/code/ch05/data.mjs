// The January orders of code/orders.mjs, and one more order that came in on 18 January for a date after the usual range
import { january, orders } from '../orders.mjs';

export const data = january;
export const later = {
  ...orders([[15021, 200004, '20280204', [['FG-CABINET-001', 5]], { erdat: '20280118' }]]),
  KNA1: [{ kunnr: '0000200004', land1: 'TH', name1: 'Nonthaburi Home Office' }],
};
