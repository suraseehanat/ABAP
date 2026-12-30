// What a keeper or accounting adds from a PC: a recount from a photo or a paper, and a file.
import type { CountAnswer, CountScan } from '../../../shared/types.ts';
import { api, ApiError } from '../../api.ts';
import { sendPhoto } from '../../photo.ts';

type Proof = Pick<CountScan, 'method' | 'note' | 'recountOf'>;
/** Records that the item exists, proved by a photo or a paper. The line has no place, because nobody stood in front of it,
 *  and no time: this happens at a desk with a network, so the server looks at its own clock. */
export async function confirmItem(roundNo: string, itemId: string, proof: Proof): Promise<string> {
  const lineId = crypto.randomUUID();
  const line: CountScan = {
    lineId, roundNo, itemId, tagNo: null, location: null, room: null, condition: null, countedAt: '', ...proof,
  };
  const [answer] = await api.post<CountAnswer[]>(`/rounds/${roundNo}/lines`, { lines: [line] });
  if (answer.refused) throw new ApiError(answer.refused, 409);
  return lineId;
}
export const attach = (lineId: string, kind: string, file: Blob) =>
  sendPhoto(`/lines/${lineId}/files?kind=${encodeURIComponent(kind)}`, file);
