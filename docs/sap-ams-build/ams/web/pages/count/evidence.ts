// What a keeper or accounting adds from a desk: a recount from a photo or a paper, a thing that was mixed up, and a file.
import type { CountAnswer, CountFollow, CountScan } from '../../../shared/types.ts';
import { api, ApiError } from '../../api.ts';

const EMPTY = { itemId: null, tagNo: null, location: null, room: null, condition: null };
/** Adds one line and gives back its number. It has no time: there is a network here, so the server looks at its own clock. */
async function addLine(roundNo: string, more: Partial<CountScan>): Promise<string> {
  if (!isSecureContext) throw new ApiError('count_insecure');            // then there is no randomUUID
  const line = { lineId: crypto.randomUUID(), roundNo, ...EMPTY, countedAt: '', ...more };
  const [answer] = await api.post<CountAnswer[]>(`/rounds/${roundNo}/lines`, { lines: [line] });
  if (answer.refused) throw new ApiError(answer.refused, 409);
  return line.lineId;
}

type Proof = Pick<CountScan, 'method' | 'note' | 'recountOf'>;
/** The item exists, proved by a photo or a paper. The line has no place, because nobody stood in front of it. */
export const confirmItem = (roundNo: string, itemId: string, proof: Proof) => addLine(roundNo, { itemId, ...proof });
/** What was seen there is another thing: this line takes the place of the wrong one. */
export const otherItem = (roundNo: string, wrong: CountFollow, tagNo: string | null, note: string) =>
  addLine(roundNo, { tagNo, note, method: 'รูป', ...wrong.found, recountOf: wrong.lineId });

export const attach = (lineId: string, kind: string, file: Blob) =>
  api.upload(`/lines/${lineId}/files?kind=${encodeURIComponent(kind)}`, file);
