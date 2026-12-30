/** Is it a day like 2027-02-15? 2027-02-30 is only a text: a computer makes 2 March out of it. */
export const isDay = (v: unknown): v is string =>
  typeof v === 'string' && /^\d{4}-\d\d-\d\d$/.test(v) && !!new Date(v).toJSON()?.startsWith(v);
