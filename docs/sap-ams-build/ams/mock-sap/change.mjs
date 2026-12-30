// The service that writes, and the buttons for everything that can go wrong with it.
import { put, today, whereAsset } from '../abap/sim/calendar.mjs';
import { abap, database } from './abap.mjs';
import { NoAnswer } from './errors.mjs';

export const services = {
  ZAMS_CHANGE_V1_SRV: {
    class: 'ZCL_ZAMS_CHANGE_V1_DPC_EXT',
    sets: { ChangeSet: { type: 'Change', key: ['message_id'] } },
    around: answerOrNot,
  },
};

let loseNext = false;
async function answerOrNot({ method }, run) {
  setClock();
  const answer = await run();                          // a refused message throws here and the button stays pressed
  if (method !== 'POST' || !loseNext) return answer;
  loseNext = false;
  throw new NoAnswer();                                // SAP has committed, the line is cut before the answer goes out
}

/** ABAP reads user, day and time from the system fields. The day is that of the calendar, not that of this computer. */
function setClock() {
  const sy = abap.builtin.sy.get();
  sy.uname.set(process.env.SAP_USER || 'AMSRFC01');
  sy.datum.set(today);
  sy.uzeit.set(new Date().toLocaleTimeString('en-GB', { timeZone: 'Asia/Bangkok' }).replaceAll(':', ''));
}

const IN_SAP = {
  location: 'STORT', room: 'RAUMN', holder_no: 'PERNR',
  tag_no: 'INVNR', serial_no: 'SERNR', counted_on: 'IVDAT', count_note: 'INVZU',
};

export const controls = {
  /** Somebody opens the asset in AS02 and leaves it open: { asset: '200012-0', user: 'AAUSER01' } */
  async lock({ asset, user }) {
    const [found] = (await database.select({ select: `SELECT * FROM "anla" WHERE ${whereAsset(asset)}` })).rows;
    if (!found) throw new Error(`The simulated SAP has no asset ${asset}`);
    const { bukrs, anln1, anln2 } = found;
    await put('ZAMS_SIM_LOCK', { bukrs, anln1, anln2, guname: user });
  },
  /** { asset: '200012-0' } */
  async unlock({ asset }) { await database.execute(`DELETE FROM "zams_sim_lock" WHERE ${whereAsset(asset)}`); },
  /** SAP saves the next message, but its answer gets lost. */
  async 'lose-answer'() { loseNext = true; },
  /** The screen layout of an asset class opens or closes a field: { asset_class: '5000', field: 'counted_on', open: true } */
  async field({ asset_class, field, open }) {
    const anlkl = asset_class.padStart(8, '0'), fieldname = IN_SAP[field];
    if (!fieldname) throw new Error(`Fields that AMS can change: ${Object.keys(IN_SAP).join(', ')}`);
    if (open) await database.execute(`DELETE FROM "zams_sim_closed" WHERE "anlkl" = '${anlkl}' AND "fieldname" = '${fieldname}'`);
    else await put('ZAMS_SIM_CLOSED', { anlkl, fieldname, layout: anlkl.slice(4) });
  },
};

/** What the accountants have set up: the year 2026 is closed, and nobody has opened the counting date for class 5000 yet. */
export async function setUp() {
  loseNext = false;
  await put('T093B', { mandt: '', bukrs: '1000', afabe: '01', abgja: '2026' });
  await controls.field({ asset_class: '5000', field: 'counted_on', open: false });
}
await setUp();
