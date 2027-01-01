// The year 2027 of the sample company, up to a scene. Everything goes through the
// functions the screens use, with the people who do it and the days of the asset
// accounting handbook. AMS_SCENE=<name> npm start plays it into an empty database.
import type { Db } from '../server/db.ts';
import { countHalls, countOffice, followUp, lockList, sendDates } from './count.ts';
import { at, sim } from './helpers.ts';
import { seed } from './seed.ts';
import { amsIsRight, approveMove, ask, firstReading, january, receiveMachine, roomChangedInSap, threeRounds } from './spring.ts';
import { november } from './year.ts';

/** at: the moment the scene shows. What play does happens before it. */
interface Step { scene: string; at: string; play: (db: Db) => Promise<void> }
export const STEPS: Step[] = [
  { scene: 'golive', at: '2027-01-11 08:00', play: firstMorning },
  { scene: 'firstread', at: '2027-01-12 05:01', play: firstReading },
  { scene: 'january', at: '2027-02-03 14:31', play: january },
  { scene: 'asked', at: '2027-02-11 10:25', play: ask },
  { scene: 'approved', at: '2027-02-12 09:15', play: approveMove },
  { scene: 'moved', at: '2027-02-15 15:06', play: receiveMachine },
  { scene: 'sent', at: '2027-02-15 15:46', play: threeRounds },
  { scene: 'conflict', at: '2027-03-02 05:10', play: roomChangedInSap },
  { scene: 'resolved', at: '2027-03-03 05:10', play: amsIsRight },
  { scene: 'november', at: '2027-11-15 09:00', play: november },
  { scene: 'counting', at: '2027-11-25 08:00', play: lockList },
  { scene: 'painting', at: '2027-11-25 14:15', play: countHalls },
  { scene: 'followup', at: '2027-11-29 08:30', play: countOffice },
  { scene: 'closed', at: '2027-12-01 15:00', play: followUp },
  { scene: 'closed-sent', at: '2027-12-01 15:16', play: sendDates },
];

/** The simulated SAP may still stand in another scene. This is the only scene that also plays without it. */
async function firstMorning(db: Db) {
  await sim('reset').catch(() => { });
  at('2027-01-11 08:00');
  await seed(db);
}

/** Plays everything up to and including the named scene, or goes on from the
 *  scene in after. Then the clock of AMS stands at that moment and runs on. */
export async function play(db: Db, scene: string, after?: string) {
  const names = STEPS.map(s => s.scene), last = names.indexOf(scene);
  if (last < 0) throw new Error(`There is no scene ${scene}. There are: ${names.join(', ')}`);
  if (!after && await db.one('select 1 from ams_company')) throw new Error('A scene needs an empty database, this one is in use');
  for (const step of STEPS.slice(after ? names.indexOf(after) + 1 : 0, last + 1)) {
    await step.play(db);
    at(step.at);
  }
}
