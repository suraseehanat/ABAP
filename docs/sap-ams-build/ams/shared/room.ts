// One rule for the name of a room, used by the screen and by the server. SAP takes any text of 8 characters and checks
// nothing, so W-01, W01 and w 1 would become three rooms in every report.
export const ROOM_LENGTH = 8;

/** How a room is written: capitals, and never more than one blank between words. */
export const roomName = (typed: string) => typed.trim().replace(/\s+/g, ' ').toUpperCase();

/** What is left without the things people mix up: signs, blanks, zeros in front, O for 0, I and L for 1. */
export function roomSound(room: string): string {
  const parts = roomName(room).replace(/O/g, '0').replace(/[IL]/g, '1').match(/\d+|[^\d\s\p{P}\p{S}]+/gu) ?? [];
  return parts.map(p => /\d/.test(p) ? String(Number(p)) : p).join('');
}
