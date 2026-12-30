// The buttons that a real SAP does not have: POST /sim/<name> with JSON. Tests and the story of the book press them.
import { changeAsset, goTo, put, startAgain, today, whereAsset } from '../abap/sim/calendar.mjs';
import { abap, database } from './abap.mjs';
import { controls as writing, setUp } from './change.mjs';
import { GatewayError } from './errors.mjs';
import { services } from './services.mjs';

export const state = { down: process.env.SAP_DOWN === '1' };

// The technical user has every right until somebody takes one away: A_S_ANLKL or S_SERVICE as a
// whole, A_S_ANLKL 00003200 for one class, S_SERVICE ZAMS_VALUE_V1_SRV for one service.
const revoked = new Set();
abap.Classes.KERNEL_AUTHORITY_CHECK.call = async ({ object, fields }) => {          // every AUTHORITY-CHECK ends here
  const name = object.get().trim(), assetClass = fields.find(f => f.id.get().trim() === 'ANLKL')?.field.get();
  abap.builtin.sy.get().subrc.set(revoked.has(name) || revoked.has(`${name} ${assetClass}`) ? 4 : 0);
};
/** SAP Gateway asks for S_SERVICE before our ABAP runs. */
export function checkService(name) {
  if (revoked.has('S_SERVICE') || revoked.has(`S_SERVICE ${name}`))
    throw new GatewayError(403, '/IWFND/CM_CONSUMER/101', `No authorization to access Service '${name}'`);
}

const controls = {
  /** {}: 11.01.2027 once more, as if the program had just been started. A story always begins there. */
  async reset() {
    revoked.clear();
    state.down = false;
    await startAgain('20270111');
    await setUp();
  },
  /** { date: '2027-06-30' } */
  async day({ date }) { await goTo(date.replaceAll('-', '')); return { day: today }; },
  /**
   * The accountant in AS02: { asset: '200012-0', from: '2027-03-01', fields: { room: 'W-01' } }. The fields have the names
   * of AMS and values as SAP keeps them: cost_center '0000001040', deactivation_date '20270630', no date '00000000'.
   */
  async change({ asset, from, fields }) { await changeAsset({ asset, from: from ?? today, fields }); },
  /** One row of any table: { table: 'T499S', row: { werks: '1100', stand: 'WH02', ktext: 'Bangna yard' } } */
  async put({ table, row }) {
    const type = abap.DDIC[table]?.type();
    if (!type) throw new Error(`The simulated SAP has no table ${table}`);
    const empty = Object.fromEntries(Object.entries(type.get()).map(([name, field]) => [name, field.get()]));
    await put(table, { ...empty, ...row });
  },
  /** { on: true }: nobody answers any more */
  async down({ on }) { state.down = on; },
  /** { object: 'A_S_ANLKL', on: false }, for one class only with asset_class: '00003200'.
   *  { object: 'S_SERVICE', on: false }, for one service only with service: 'ZAMS_VALUE_V1_SRV' */
  async right({ object, asset_class, service, on }) {
    if (service && !services[service]) throw new Error(`There is no service ${service}`);
    const only = asset_class ?? service ?? '';
    const right = `${object} ${only}`.trim();
    if (!on) revoked.add(right);
    else for (const r of revoked) if (r === right || (!only && r.startsWith(right))) revoked.delete(r);
  },
  /** Every row SAP has about an asset: { asset: '200012-0' } */
  async state({ asset }) {
    const all = {}, where = whereAsset(asset);
    for (const table of ['anla', 'anlz', 'anlb', 'anlc', 'acdoca']) {
      const condition = table === 'acdoca' ? where.replace('"bukrs"', '"rbukrs"') : where;
      all[table] = (await database.select({ select: `SELECT * FROM "${table}" WHERE ${condition}` })).rows;
    }
    return all;
  },
  ...writing,
};

export async function control(name, body) {
  if (!controls[name]) throw new GatewayError(404, 'SIM', `No control ${name}. There are: ${Object.keys(controls).join(', ')}`);
  try {
    return (await controls[name](JSON.parse(body || '{}'))) ?? { ok: true };
  } catch (e) {
    throw new GatewayError(400, 'SIM', e.message);
  }
}
