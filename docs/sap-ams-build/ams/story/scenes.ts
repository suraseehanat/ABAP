// Plays the year 2027 of the sample company up to a scene, through the same functions the screens use.
import { setNow } from '../server/clock.ts';
import type { Db } from '../server/db.ts';
import { seed } from './seed.ts';

type Step = { scene: string; at: string; play: (db: Db) => Promise<void> };
export const STEPS: Step[] = [
  { scene: 'golive', at: '2027-01-11T08:00:00+07:00', play: seed },
];

/** Plays all steps up to and including the named scene. The clock of AMS then stands at that moment and runs on. */
export async function play(db: Db, scene: string) {
  const last = STEPS.map(s => s.scene).lastIndexOf(scene);
  if (last < 0) throw new Error(`unknown scene ${scene}: ${STEPS.map(s => s.scene).join(', ')}`);
  for (const s of STEPS.slice(0, last + 1)) { setNow(s.at); await s.play(db); }
}
