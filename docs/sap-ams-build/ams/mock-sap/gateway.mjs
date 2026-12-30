// The part of SAP Gateway that AMS uses, OData V2 in JSON: it takes the URL apart and lets the ABAP answer.
import { abap, call, has, refusal, rowType } from './abap.mjs';
import { GatewayError } from './errors.mjs';
import { entry, internal } from './json.mjs';
import { metadata, serviceDocument } from './metadata.mjs';
import { services } from './services.mjs';

export const ROOT = '/sap/opu/odata/sap/';
const notFound = segment =>
  new GatewayError(404, '005056A509B11EE1B9A8FEC11C21578E', `Resource not found for the segment '${segment}'.`);

/** Answers one request with { status, type, body }. host: the address the caller used, for the links in the answer. */
export async function answer({ method, url, body, host }) {
  const [name, rest = ''] = decodeURIComponent(url.pathname).slice(ROOT.length).split(/\/(.*)/s);
  const service = url.pathname.startsWith(ROOT) && services[name];
  if (!service)
    throw new GatewayError(403, '/IWFND/MED/170', `No service found for namespace '', name '${name}', version '0001'`);
  if (rest === '$metadata') return { status: 200, type: 'application/xml', body: metadata(name, service) };
  if (!rest) return json(200, serviceDocument(service));

  const [, setName, key] = /^(\w+)(?:\((.*)\))?$/s.exec(rest) ?? [], definition = service.sets[setName];
  if (!definition) throw notFound(rest);
  abap.builtin.sy.get().langu.set(url.searchParams.get('sap-language') === 'TH' ? '2' : 'E');
  const set = {
    class: service.class, name: setName, key: definition.key,
    type: `${name}.${definition.type}`, url: `${host}${ROOT}${name}/${setName}`,
  };
  const run = () => method === 'POST' ? create(set, body) : key === undefined ? list(set, url) : one(set, key);
  try {
    return await (service.around ? service.around({ method, setName, body }, run) : run());
  } catch (e) {
    const r = refusal(e);
    throw r ? new GatewayError(r.status, r.code, r.text) : e;
  }
}
const json = (status, d) => ({ status, type: 'application/json;charset=utf-8', body: JSON.stringify({ d }) });

/** AssetSet and get_entity give assetset_get_entity, the method SEGW generates and the service redefines. */
function methodOf(set, operation) {
  const method = `${set.name}_${operation}`.toLowerCase();
  if (!has(set.class, method))
    throw new GatewayError(501, '/IWBEP/CM_MGW_RT/021', `Method '${method.toUpperCase()}' not implemented`);
  return method;
}

async function one(set, key) {
  const parts = [...key.matchAll(/(?:(\w+)=)?(?:datetime)?'((?:[^']|'')*)'/g)];
  if (parts.length !== set.key.length) throw notFound(`${set.name}(${key})`);
  const values = parts.map(([, name, value], i) => ({ property: name ?? set.key[i], value: internal(value) }));
  const { result } = await call(set.class, methodOf(set, 'get_entity'), 'ER_ENTITY', values);
  return json(200, entry(set, result));
}

async function list(set, url) {
  const method = methodOf(set, 'get_entityset'), fields = rowType(set.class, set.name).get();
  const filters = filter(url.searchParams.get('$filter') ?? '');
  const unknown = filters.find(f => !(f.property in fields));
  if (unknown)
    throw new GatewayError(400, '/IWBEP/CM_MGW_RT/020', `Property ${unknown.property} not found in type ${set.type}`);
  const names = ['filter', 'skiptoken', 'top', 'skip', 'orderby', 'inlinecount'];
  const option = name => url.searchParams.get(`$${name}`) ?? '';
  const options = Object.fromEntries(names.map(name => [name, option(name)]));
  const { result, next } = await call(set.class, method, 'ET_ENTITYSET', filters, options);
  const results = result.array().map(row => entry(set, row));
  return json(200, next ? { results, __next: nextLink(set, url, next) } : { results });
}

/** The same request with the token of the next page. SAP Gateway leaves out $skip and $top as well. */
function nextLink(set, url, token) {
  const query = new URLSearchParams(url.searchParams);
  for (const p of ['$skip', '$top']) query.delete(p);
  query.set('$skiptoken', token);
  return `${set.url}?${query}`;
}

async function create(set, body) {
  const values = Object.entries(JSON.parse(body)).filter(([, v]) => v !== null && typeof v !== 'object')
    .map(([property, v]) => ({ property, value: internal(String(v)) }));
  const { result } = await call(set.class, methodOf(set, 'create_entity'), 'ER_ENTITY', values);
  return json(201, entry(set, result));
}

/** name eq 'value' and ... For anything else SAP Gateway makes no select options, and the service has to notice that. */
function filter(text) {
  const part = /(\w+) (eq|ne|gt|ge|lt|le) (?:datetime)?'((?:[^']|'')*)'/g;
  if (!/^(\s+and\s+)*$/.test(text.replace(part, ''))) return [];
  return [...text.matchAll(part)].map(m => ({ property: m[1], option: m[2].toUpperCase(), value: internal(m[3], '000000') }));
}
