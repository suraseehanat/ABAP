// One clock for the whole server. AMS_NOW or the story scripts can set it to a day of the book.
let offset = process.env.AMS_NOW ? Date.parse(process.env.AMS_NOW) - Date.now() : 0;

export const now = () => new Date(Date.now() + offset);
export const setNow = (iso: string) => { offset = Date.parse(iso) - Date.now(); };

/** The day in Thailand as 2027-02-16, whatever clock the server runs on. */
export const today = (at = now()) => new Intl.DateTimeFormat('en-CA', { timeZone: 'Asia/Bangkok' }).format(at);
