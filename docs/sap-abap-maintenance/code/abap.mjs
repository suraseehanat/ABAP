// Helpers of build.mjs: dictionary XML, program XML, and a report without its selection screen.

const TYPES = { CHAR: 'C', NUMC: 'N', DATS: 'D', TIMS: 'T', CURR: 'P', QUAN: 'P', DEC: 'P', INT4: 'X', UNIT: 'C', CUKY: 'C', LANG: 'C', CLNT: 'C' };
export const INITIAL = (kind, length) => ({ NUMC: '0'.repeat(length), DATS: '00000000', TIMS: '000000', CURR: 0, QUAN: 0, DEC: 0, INT4: 0 }[kind] ?? '');

export function columns({ key = '', fields = '' }) {
  const parse = (list, isKey) => list.split(',').map((x) => x.trim()).filter(Boolean).map((spec) => {
    const [name, kind, size = '10'] = spec.split(/\s+/);
    if (!TYPES[kind]) throw new Error(`unknown type in "${spec}"`);
    const [length, decimals] = size.split('.').map(Number);
    return { name, kind, length, decimals, isKey };
  });
  return [{ name: 'MANDT', kind: 'CLNT', length: 3, isKey: true }, ...parse(key, true), ...parse(fields, false)];
}

export function tableXml(name, table) {
  const pad = (n) => String(n).padStart(6, '0');
  const field = ({ name: f, kind, length, decimals, isKey }) => {
    const packed = TYPES[kind] === 'P';
    const memory = kind === 'INT4' ? 4 : packed ? Math.floor(length / 2) + 1 : length * 2;
    return `<DD03P><FIELDNAME>${f}</FIELDNAME>${isKey ? '<KEYFLAG>X</KEYFLAG>' : ''}<ADMINFIELD>0</ADMINFIELD><INTTYPE>${TYPES[kind]}</INTTYPE><INTLEN>${pad(memory)}</INTLEN><DATATYPE>${kind}</DATATYPE><LENG>${pad(length)}</LENG>${decimals ? `<DECIMALS>${pad(decimals)}</DECIMALS>` : ''}</DD03P>`;
  };
  return xml('TABL', `<DD02V><TABNAME>${name}</TABNAME><DDLANGUAGE>E</DDLANGUAGE><TABCLASS>TRANSP</TABCLASS><CLIDEP>X</CLIDEP><DDTEXT>${table.text}</DDTEXT><CONTFLAG>A</CONTFLAG></DD02V><DD03P_TABLE>${columns(table).map(field).join('')}</DD03P_TABLE>`);
}

export const xml = (type, values) => `<?xml version="1.0" encoding="utf-8"?>
<abapGit version="v1.0.0" serializer="LCL_OBJECT_${type}" serializer_version="v1.0.0"><asx:abap xmlns:asx="http://www.sap.com/abapxml" version="1.0"><asx:values>${values}</asx:values></asx:abap></abapGit>
`;
export const programXml = (name, isInclude) => xml('PROG', `<PROGDIR><NAME>${name.toUpperCase()}</NAME><SUBC>${isInclude ? 'I' : '1'}</SUBC><RLOAD>E</RLOAD></PROGDIR>`);
export const typePoolXml = (name) => xml('TYPE', `<DDTEXT>${name}</DDTEXT>`);
export const classXml = (name) => xml('CLAS', `<VSEOCLASS><CLSNAME>${name.toUpperCase()}</CLSNAME><LANGU>E</LANGU><DESCRIPT>${name}</DESCRIPT><STATE>1</STATE><CLSCCINCL>X</CLSCCINCL><FIXPT>X</FIXPT><UNICODE>X</UNICODE></VSEOCLASS>`);
export const interfaceXml = (name) => xml('INTF', `<VSEOINTERF><CLSNAME>${name.toUpperCase()}</CLSNAME><LANGU>E</LANGU><DESCRIPT>${name}</DESCRIPT><EXPOSURE>2</EXPOSURE><STATE>1</STATE><UNICODE>X</UNICODE></VSEOINTERF>`);

// SELECT SINGLE * FROM vbup. without INTO fills the work area of TABLES, which the transpiler does not do.
const withInto = (source) => source.replace(/^([ \t]*SELECT\s+SINGLE\s+\*\s+FROM\s+)(\w+)\b([^.]*\.)/gim,
  (all, head, table, rest) => (/\bINTO\b/i.test(rest) ? all : `${head}${table} INTO ${table}${rest}`));

// READ TABLE itab WITH KEY ... without INTO fills the header line of itab. The transpiler leaves the header as it was.
export function headerLines(sources) {
  const names = new Set();
  for (const source of sources) {
    const text = source.replace(/^\*.*$/gm, '').replace(/"[^\n']*$/gm, '');
    for (const [, name] of text.matchAll(/\bBEGIN\s+OF\s+(\w+)\s+OCCURS\b/gi)) names.add(name.toLowerCase());
    for (const [, name] of text.matchAll(/(?:^|[,:]|\bDATA)\s*(\w+)\s+(?:TYPE|LIKE)\b[^,.]*?(?:WITH\s+HEADER\s+LINE|\bOCCURS\s+\d+)/gim)) names.add(name.toLowerCase());
    for (const [, list] of text.matchAll(/^\s*FORM\s+\w+\s+TABLES\s+([\s\S]*?)(?=\bUSING\b|\bCHANGING\b|\.)/gim)) {
      for (const [, name] of list.matchAll(/(\w+)(?:\s+(?:STRUCTURE|TYPE|LIKE)\s+\S+)?/gi)) names.add(name.toLowerCase());
    }
  }
  return names;
}
const withHeader = (source, headers) => source.replace(/^([ \t]*READ\s+TABLE\s+)(\w+)\b([^.]*\.)/gim,
  (all, head, table, rest) => (headers.has(table.toLowerCase()) && !/\b(INTO|ASSIGNING|TRANSPORTING)\b/i.test(rest) ? `${head}${table} INTO ${table}${rest}` : all));

// The transpiler knows no selection screen. Its statements become DATA, INITIALIZATION and AT SELECTION-SCREEN become
// FORMs that run.mjs calls in the order SAP does: initialization, input, at selection-screen, start-of-selection.
export function forSimulation(source, headers = new Set()) {
  const names = [];
  const defaults = [];
  const item = (kind, text) => {
    const [, name, rest] = text.trim().match(/^(\S+)\s*([\s\S]*)$/);
    names.push(name.toLowerCase());
    if (kind === 'SELECT-OPTIONS') {
      const [, ref] = rest.match(/FOR\s+(\S+)/i);
      return `DATA ${name} LIKE RANGE OF ${ref} WITH HEADER LINE.`;
    }
    const type = rest.match(/\b(?:TYPE|LIKE)\s+[^\s,]+(?:\s+LENGTH\s+\d+)?(?:\s+DECIMALS\s+\d+)?/i)?.[0] ?? 'TYPE c LENGTH 1';
    const value = rest.match(/\bDEFAULT\s+('[^']*'|\S+)/i)?.[1];
    if (value) defaults.push(`  ${name} = ${value}.`);
    return `DATA ${name} ${type}.`;
  };
  let text = withHeader(withInto(source), headers).replace(/^[ \t]*SELECTION-SCREEN\b[\s\S]*?\.[ \t]*$/gim, '');
  text = text.replace(/^[ \t]*(PARAMETERS|SELECT-OPTIONS)\b\s*(:?)([\s\S]*?)\.[ \t]*(?:"[^\n]*)?$/gim, (_, kind, colon, body) =>
    (colon ? body.split(',') : [body]).map((one) => item(kind.toUpperCase(), one.replace(/"[^\n]*/g, ''))).join('\n'));
  const EVENT = /^[ \t]*(INITIALIZATION|AT SELECTION-SCREEN(?: OUTPUT| ON [^.]*)?|START-OF-SELECTION|END-OF-SELECTION|TOP-OF-PAGE|AT LINE-SELECTION|AT USER-COMMAND)\s*\.[ \t]*$/gim;
  const events = [...text.matchAll(EVENT)];
  let out = text;
  for (const [i, event] of [...events.entries()].reverse()) {
    const kind = event[1].toUpperCase();
    if (kind === 'START-OF-SELECTION' || kind === 'END-OF-SELECTION') continue;
    const from = event.index;
    const rest = text.slice(from);
    const stop = rest.slice(event[0].length).search(/^[ \t]*(INCLUDE\s|FORM\s|CLASS\s|START-OF-SELECTION|END-OF-SELECTION|AT |TOP-OF-PAGE|INITIALIZATION)/im);
    const to = stop < 0 ? text.length : from + event[0].length + stop;
    const form = { INITIALIZATION: 'zsim_initialization', 'AT SELECTION-SCREEN': 'zsim_at_selection_screen' }[kind] ?? `zsim_event_${i}`;
    out = `${out.slice(0, from)}FORM ${form}.${text.slice(from + event[0].length, to)}\nENDFORM.\n${out.slice(to)}`;
  }
  if (defaults.length) out += `\nFORM zsim_defaults.\n${defaults.join('\n')}\nENDFORM.\n`;
  return { source: out, names };
}
