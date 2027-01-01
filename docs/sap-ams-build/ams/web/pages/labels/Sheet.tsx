// The labels as they come out of the printer. The same element is the preview on the screen, in millimetres.
import type { TagRow } from '../../../shared/types.ts';
import { ApiError } from '../../api.ts';
import './sheet.css';

export type Paper = 'roll' | 'a4';

export const Sheet = ({ labels, paper }: { labels: TagRow[]; paper: Paper }) => (
  <div className={`tag-sheet ${paper}`}>
    {labels.map(l => (
      <div className="tag-label" key={l.tagNo}>
        <img src={`/api/labels/${l.tagNo}/qr`} alt={`QR ${l.tagNo}`} />
        <div>
          <small>ไทยแคบิเนต</small>
          <b>{l.tagNo}</b>
          <span>{l.name ?? l.reservedFor}</span>
        </div>
      </div>
    ))}
  </div>
);

/** Waits until every QR stands on the sheet. A label without its QR must not be printed, nor counted as printed. */
export async function sheetReady() {
  const codes = document.querySelectorAll<HTMLImageElement>('.tag-sheet img');
  await Promise.all(Array.from(codes, i => i.decode())).catch(() => { throw new ApiError('offline'); });
}
