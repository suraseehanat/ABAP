// Stands in for SAP Gateway while you have no SAP system: one entity set, OData V2 JSON.
// The answer comes from the ABAP of the book (abap/src), run as JavaScript. Run "npm run abap:build" first.
import http from 'node:http';
import { initializeABAP } from '../abap/output/init.mjs';

const SERVICE = '/sap/opu/odata/sap/ZAMS_ASSET_V1_SRV';
const user = process.env.SAP_USER || 'AMSRFC01', password = process.env.SAP_PASSWORD || 'demo';

await initializeABAP();
const { ABAP, Classes } = { ABAP: globalThis.abap, Classes: globalThis.abap.Classes };
await Classes.ZCL_AMS_SIM_DATA.fill();

async function readAsset(k) {   // the way SAP Gateway calls the service: keys in, one row out
  const keys = await new Classes.ZCL_AMS_SIM_KEYS().constructor_();
  const row = keys.ms_keys.get();
  for (const f of ['company_code', 'asset_no', 'sub_no']) row[f].set(k[f] ?? '');
  row.key_date.set((k.key_date ?? '').replaceAll('-', ''));
  const service = await new Classes.ZCL_ZAMS_ASSET_V1_DPC_EXT().constructor_();
  const asset = (await service.get({ io_keys: new ABAP.types.ABAPObject().set(keys) })).get();
  return Object.fromEntries(Object.entries(asset).map(([f, v]) => [f, String(v.get()).trimEnd()]));
}

// DATS 20270216 -> /Date(1802736000000)/ : midnight UTC, the way OData V2 writes Edm.DateTime
const edmDate = d => /^(0{8})?$/.test(d) ? null
  : `/Date(${Date.UTC(+d.slice(0, 4), +d.slice(4, 6) - 1, +d.slice(6, 8))})/`;

// SAP Gateway runs the ALPHA conversion on its way out unless the service switches it off. SAP_ZEROS=1 keeps the zeros.
const alpha = v => process.env.SAP_ZEROS === '1' ? v : v.replace(/^0+(?=\d+$)/, '');

const error = (res, status, code, value) => {
  res.writeHead(status, { 'content-type': 'application/json' });
  res.end(JSON.stringify({ error: { code, message: { lang: 'en', value } } }));
};

export const server = http.createServer(async (req, res) => {
  try {
    if (process.env.SAP_DOWN === '1') return req.socket.destroy();
    if (req.headers.authorization !== 'Basic ' + Buffer.from(`${user}:${password}`).toString('base64')) {
      res.writeHead(401, { 'www-authenticate': 'Basic realm="SAP NetWeaver Application Server"' });
      return res.end();
    }
    const url = decodeURIComponent(new URL(req.url, 'http://sap').pathname);
    const m = /^\/AssetSet\((.+)\)$/.exec(url.startsWith(SERVICE) ? url.slice(SERVICE.length) : '');
    if (!m) return error(res, 404, '005056A509B11EE1B9A8FEC11C21578E', `Resource not found for the segment '${url.split('/').pop()}'.`);
    const key = Object.fromEntries([...m[1].matchAll(/(\w+)=(?:datetime)?'([^']*)'/g)].map(x => [x[1], x[2].slice(0, x[1] === 'key_date' ? 10 : 99)]));
    const a = await readAsset(key);
    const uri = `http://${req.headers.host}${SERVICE}/AssetSet(company_code='${a.company_code}',asset_no='${alpha(a.asset_no)}',sub_no='${alpha(a.sub_no)}',key_date=datetime'${key.key_date}T00%3A00%3A00')`;
    res.writeHead(200, { 'content-type': 'application/json;charset=utf-8' });
    res.end(JSON.stringify({ d: {
      __metadata: { id: uri, uri, type: 'ZAMS_ASSET_V1_SRV.Asset' },
      ...a, asset_no: alpha(a.asset_no), sub_no: alpha(a.sub_no), asset_class: alpha(a.asset_class), cost_center: alpha(a.cost_center),
      key_date: edmDate(a.key_date), deactivation_date: edmDate(a.deactivation_date),
    } }));
  } catch (e) {
    const status = +(e.http_status_code?.get?.() ?? 0);
    if (status) return error(res, status, 'SY/530', e.message.get().trimEnd());
    console.error(e);
    error(res, 500, 'ZAMS/999', 'Internal error');
  }
});

// a real authorization test needs a role; here the technical user may only see the listed asset classes
const allowed = (process.env.SAP_CLASSES || '00002000').split(',');
Classes.KERNEL_AUTHORITY_CHECK.call = async ({ fields }) => {
  const value = id => fields.find(f => f.id.get().trim() === id)?.field.get().trim();
  ABAP.builtin.sy.get().subrc.set(allowed.includes(value('ANLKL')) ? 0 : 4);
};

server.listen(+(process.env.SAP_PORT || 8000), process.env.HOST || '127.0.0.1', () => console.log('simulated SAP on', server.address().port));
