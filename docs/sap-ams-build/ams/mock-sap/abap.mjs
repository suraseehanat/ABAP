// Runs the ABAP of the book. The transpiled ABAP has one memory for everybody (sy-subrc for example), so one request at a time.
import { existsSync } from 'node:fs';
import { resolve } from 'node:path';
import { pathToFileURL } from 'node:url';
import { today } from '../abap/sim/calendar.mjs';

const output = resolve(import.meta.dirname, '..', process.env.ABAP_OUTPUT || 'abap/output', 'init.mjs');
if (!existsSync(output)) {
  console.error(`Run npm run abap:build first, ${output} is missing.`);
  process.exit(1);
}
await import(pathToFileURL(output).href);
export const { abap } = globalThis;
export const database = abap.context.databaseConnections.DEFAULT;

let last = Promise.resolve();
export const oneAtATime = work => (last = last.then(work, work));

/** An empty variable with the type of a parameter, as SAP Gateway creates it before it calls the method. */
function parameter(className, method, name) {
  for (let c = abap.Classes[className]; c?.METHODS; c = Object.getPrototypeOf(c)) {
    const p = Object.hasOwn(c, 'METHODS') && c.METHODS[method.toUpperCase()]?.parameters[name];
    if (p) return p.type();
  }
}
export const has = (className, method) => method in abap.Classes[className].prototype;

/** One row of an entity set, taken from whichever method the service has. */
export const rowType = (className, setName) =>
  parameter(className, `${setName}_GET_ENTITYSET`, 'ET_ENTITYSET')?.getRowType()
  ?? parameter(className, `${setName}_GET_ENTITY`, 'ER_ENTITY')
  ?? parameter(className, `${setName}_CREATE_ENTITY`, 'ER_ENTITY');

/**
 * Calls a method of a data provider class. values: keys, filters or the entry of a POST, as { property, value }.
 * options: what the URL says besides, as { skiptoken, top, ... }.
 */
export async function call(className, method, output, values, options) {
  try {
    const answer = await run(className, method, output, values, options);
    await database.commit();                          // the end of a request is a database commit, as in SAP
    return answer;
  } catch (e) {
    await database.rollback();
    throw e;
  }
}

async function run(className, method, output, values, options = {}) {
  const result = parameter(className, method, output), context = parameter(className, method, 'ES_RESPONSE_CONTEXT');
  const request = new abap.types.ABAPObject().set(await requestWith(values, options));
  setClock();
  const service = await new abap.Classes[className]().constructor_();
  await service[method]({
    io_tech_request_context: request, io_data_provider: request,
    [output.toLowerCase()]: result, es_response_context: context,
  });
  return { result, next: context?.get().skiptoken.get() ?? '' };
}

/** ABAP reads user, day and time from the system fields. The day is that of the calendar, not that of this computer. */
function setClock() {
  const sy = abap.builtin.sy.get();
  sy.uname.set(process.env.SAP_USER || 'AMSRFC01');
  sy.datum.set(today);
  sy.uzeit.set(new Date().toLocaleTimeString('en-GB', { timeZone: 'Asia/Bangkok' }).replaceAll(':', ''));
}

async function requestWith(values, options) {
  const string = v => new abap.types.String().set(v);
  const request = await new abap.Classes.ZCL_AMS_SIM_REQUEST().constructor_();
  for (const { property, value, option = 'EQ' } of values)
    await request.add({ iv_property: string(property.toUpperCase()), iv_value: string(value), iv_option: string(option) });
  for (const [name, value] of Object.entries(options)) request[name].set(value);
  return request;
}

/** What a refused call says: the message of SAP when the service passed one on, our own text otherwise. */
export function refusal(e) {
  if (!e.http_status_code) return null;
  const message = e.message_container?.get();
  return {
    status: +e.http_status_code.get(),
    code: message ? `${message.id.get().trim()}/${message.number.get()}` : 'SY/530',
    text: (message ? message.text : e.message_unlimited).get().trimEnd(),
  };
}
