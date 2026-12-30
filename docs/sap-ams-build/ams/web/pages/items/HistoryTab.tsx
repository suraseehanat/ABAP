// One line of time for both systems, so that nobody has to know where an event is kept.
import type { HistoryLine } from '../../../shared/types.ts';
import { api } from '../../api.ts';
import { day, Empty, Strip, useLoad, Waiting } from '../../ui.tsx';
import { GoLink } from './GoLink.tsx';
import { sentence } from './history.ts';

const PAGE_OF: [RegExp, string][] = [[/^RQ-/, '/requests/'], [/^CR-/, '/rounds/'], [/^M-/, '/items/']];

export function HistoryTab({ itemId }: { itemId: string }) {
  const { data, error } = useLoad(() => api.get<HistoryLine[]>(`/items/${itemId}/history`));
  if (error) return <Strip design="Negative">{error}</Strip>;
  if (!data) return <Waiting />;
  if (!data.length) return <Empty title="ยังไม่มีประวัติ" />;
  return (
    <ol className="card item-history">
      {data.map((l, n) => (
        <li key={n}>
          <time dateTime={l.on}>{day(l.on)}</time>
          <div>{whole(sentence(l))}<small>{l.source} <Reference line={l} /></small></div>
        </li>
      ))}
    </ol>
  );
}
function Reference({ line: { ref, by } }: { line: HistoryLine }) {
  const page = ref && PAGE_OF.find(([sign]) => sign.test(ref))?.[1];
  return <>{page ? <GoLink to={page + ref}>{ref}</GoLink> : ref} {by && `โดย ${by}`}</>;
}
/** W-02 stays in one piece at the end of a line: numbers with a hyphen are not broken there. */
const whole = (text: string) => text.split(/(\w+(?:-\w+)+)/)
  .map((part, i) => i % 2 ? <span key={i} className="unbroken">{part}</span> : part);
