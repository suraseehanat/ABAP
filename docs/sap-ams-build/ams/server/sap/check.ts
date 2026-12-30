// Tries the four services of AMS in the SAP system that SAP_URL names, the simulated one or a real one. It only
// reads. The change it sends is a test run with the room the asset has already, so nothing in SAP can differ after it.
//   npm run check-sap -- 1000 200012-0 2027-01-11          company code, an asset that is in use, a day
import { today } from '../clock.ts';
import { connect, systemFromEnv, urlFromEnv } from './client.ts';
import { zeros, type SapAssetRow } from './convert.ts';
import { sap, SapError, type SapErrorKind } from './index.ts';

const [companyCode = '1000', asset = '200012-0', day = today()] = process.argv.slice(2);
const [assetNo, subNo = '0'] = asset.split('-');
const key = { companyCode, assetNo: zeros(assetNo, 12), subNo: zeros(subNo, 4) };
let one: SapAssetRow | undefined;

function expect(ok: unknown, what: string) { if (!ok) throw new Error(what); }
/** Some questions have to be refused, and in the way AMS expects. */
async function refused(question: Promise<unknown>, kind: SapErrorKind, text = '') {
  const e = await question.then(() => new Error('SAP has answered, but it should have refused'), e => e);
  if (!(e instanceof SapError) || e.kind !== kind || !e.message.startsWith(text)) throw e;
  return e.message;
}

const STEPS: [name: string, step: () => Promise<string>][] = [
  ['login, and the codes', async () => {
    const { plants, locations, costCenters } = await sap.codes();
    return `${plants.length} plants, ${locations.length} locations, ${costCenters.length} cost centers`;
  }],
  ['one asset', async () => {
    one = await sap.asset(key, day);
    return `${one.description}, ${one.plant} ${one.location} ${one.room ?? '-'}, plan ${one.value_date}: ${one.nbv}`;
  }],
  ['an asset that does not exist', () => refused(sap.asset({ ...key, assetNo: '999999999999' }, day), 'not_found')],
  ['a list without a day', () => refused(connect(systemFromEnv).read(
    `/sap/opu/odata/sap/ZAMS_ASSET_V1_SRV/AssetSet?$format=json&$filter=company_code%20eq%20'${companyCode}'`),
    'service', 'Filter not supported')],
  ['the whole company, all pages', async () => {
    const rows = await sap.assets(companyCode, day), same = rows.find(r => r.asset_no === key.assetNo && r.sub_no === key.subNo);
    expect(JSON.stringify(same) === JSON.stringify(one), `the list says something else about ${asset}`);
    return `${rows.length} assets`;
  }],
  ['posted values of the month before', async () => {
    const [year, month] = day.split('-').map(Number), last = new Date(Date.UTC(year, month - 1, 0));
    const rows = await sap.values(companyCode, '01', last.getUTCFullYear(), last.getUTCMonth() + 1);
    const sum = rows.reduce((s, r) => s + Number(r.period_dep), 0).toFixed(2);
    return `${rows.length} assets, depreciation ${sum}. Compare it with the depreciation run`;
  }],
  ['the right to change, as a test run', async () => {
    expect(one, 'not tried, the asset could not be read');
    await sap.change({
      message_id: 'CHECK', kind: 'MOVE', company_code: companyCode, asset_no: key.assetNo, sub_no: key.subNo,
      effective_on: day, fields: 'room', room: one!.room, test_run: 'X',
    });
    return 'our own check passed, the BAPI was not called (same room)';
  }],
  ['a message SAP never got', async () => {
    expect(await sap.changeResult('CHECK') === null, 'SAP has kept the message of a test run');
    return 'SAP does not know it';
  }],
];

function failed(name: string, e: any) {
  process.exitCode = 1;
  const parts = [e.kind, e.id && `${e.id} ${e.no}`, e.message];
  console.log(`FAIL  ${name}\n      ${parts.filter(Boolean).join(' · ')}`);
}
async function askAll() {
  for (const [name, step] of STEPS) {
    try { console.log(`ok    ${name}: ${await step()}`); } catch (e: any) {
      failed(name, e);
      // every further attempt brings the user closer to being locked
      if (e.kind === 'login') return;
    }
  }
}
console.log(`${urlFromEnv()}  company ${companyCode}  asset ${asset}  day ${day}`);
// with wrong settings all eight would fail for the same reason
try { systemFromEnv(); await askAll(); } catch (e) { failed('the settings of AMS', e); }
