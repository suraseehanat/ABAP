// Production orders of January 2028 and their confirmations. See tools/CANON.md.
// [order, material, target quantity, basic start date, [[operation, posting date, time, yield, scrap, reason, text, reversed], ...]]
const FRAME = 'SF-FRAME-001';
const CABINET = 'FG-CABINET-001';
const list = [
  [1001701, FRAME, 103, '20280104', [
    ['0010', '20280104', '164000', 103, 0], ['0020', '20280105', '163500', 51, 1, 'W010'], ['0020', '20280106', '163000', 49, 2, 'W020', 'Jig W-07']]],
  [1001702, CABINET, 60, '20280105', [['0010', '20280107', '162000', 60, 0]]],
  [1001703, FRAME, 103, '20280106', [
    ['0010', '20280106', '165000', 103, 0], ['0020', '20280107', '164500', 50, 2, 'W010'], ['0020', '20280110', '163000', 48, 3, 'W010']]],
  [1001704, CABINET, 100, '20280110', [['0010', '20280112', '161500', 99, 1, 'W010']]],
  [1001705, FRAME, 103, '20280111', [
    ['0010', '20280111', '164000', 103, 0], ['0020', '20280112', '163000', 50, 40, 'W010', '', true], ['0020', '20280112', '164000', 50, 4, 'W010'], ['0020', '20280113', '163000', 49, 0]]],
  [1001706, CABINET, 60, '20280113', [['0010', '20280114', '162500', 60, 0]]],
  [1001707, CABINET, 40, '20280114', [['0010', '20280117', '161000', 39, 1, 'W010']]],
  [1001708, FRAME, 103, '20280114', [
    ['0010', '20280117', '164000', 103, 0], ['0020', '20280118', '163000', 48, 2, 'W010'], ['0020', '20280119', '163000', 50, 2, 'W010']]],
  [1001709, FRAME, 103, '20280118', [
    ['0010', '20280118', '165000', 60, 0], ['0010', '20280119', '151000', 43, 0], ['0020', '20280119', '212000', 0, 2, 'W020', 'Jig W-07']]],
  [1001710, CABINET, 60, '20280119', []],
];

/** the tables as they stand at the end of a day */
function asOf(day) {
  const out = { AFKO: [], AFPO: [], AFRU: [] };
  let number = 22040;
  for (const [order, matnr, gamng, gstrp, rows] of list) {
    const aufnr = String(order).padStart(12, '0');
    const last = matnr === FRAME ? '0020' : '0010';
    const first = number + 1;
    number += matnr === FRAME ? 2 : 1;
    const counter = {};
    let good = 0;
    for (const [vornr, budat, erzet, lmnga, xmnga, grund = '', ltxa1 = '', reversed = false] of rows) {
      if (budat > day) continue;
      const rueck = String(vornr === last ? number : first).padStart(10, '0');
      const next = () => String(counter[vornr] = (counter[vornr] ?? 0) + 1).padStart(8, '0');
      const row = { rueck, ersda: budat, erzet, budat, aufnr, vornr, meinh: 'PC', lmnga, xmnga };
      const rmzhl = next();
      out.AFRU.push({ ...row, rmzhl, grund, ltxa1, stokz: reversed ? 'X' : '' });
      if (reversed) out.AFRU.push({ ...row, rmzhl: next(), stzhl: rmzhl });
      else if (vornr === last) good += lmnga;
    }
    out.AFKO.push({ aufnr, gstrp, gamng, gmein: 'PC', igmng: good });
    out.AFPO.push({ aufnr, posnr: '0001', matnr, dwerk: '1000' });
  }
  return out;
}

export const data = asOf('20280119');
export const yesterday = asOf('20280118');
