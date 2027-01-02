// Thai line breaking: the browser's ICU dictionary splits loan words (สต็|อก) and mis-reads their neighbours.
// words(text): segments with those words kept whole.  nb(text): escaped HTML where a word the browser would cut is wrapped in .nb
const { esc } = require('./sapgui');
const seg = new Intl.Segmenter('th', { granularity: 'word' }), cut = s => [...seg.segment(s)].map(x => x.segment);
const LOAN = /(สต็อก|แท็บ|ล็อต|เช็กลิสต์|เช็ก|ออร์เดอร์|ออเดอร์|เลเดอร์|สติกเกอร์|โลจิสติกส์|เคาน์เตอร์|กระทบ|แสดง|กำหนด|บอก(?=ว่า)|กว้าง(?=กว่า)|ยอด|ยอม|สอง|ครบ|กรอก|ค่าธรรมเนียม|เพราะ|หนึ่ง|ตอน(?=มี)|ของเข้า|ของออก|ของคงเหลือ|ความยาว|บทที่|ภาคผนวก|เป็น(?=กลุ่ม)|กลุ่ม|กล่อง|พาเลต|รายได้|รายละเอียด|ใบรับรอง|สีหน้าต่าง|เครื่องมือ|น้ำหนัก|ล่วงหน้า|ความหมาย|ตัดสินใจ|สิ่งแวดล้อม|ขั้นตอน|หน้าจอ|แก้ที่|ผู้ดูแล|ผู้ถือครอง|ผู้ตรวจสอบ|ที่ตั้ง|คำตอบ|ใบรับซาก)/;
const KEEP = /(T-codes?|บทที่[ \u00a0]\d+(?:\.\d+)?|ภาคผนวก[ \u00a0][A-Z](?![a-z])|[A-Z]{2}-[A-Z]+-\d{2,3}(?![\w-])|F-\d\d|รูปที่ [\dA-Z]+-\d+|ข้อ \d+|ขั้นที่ \d+|[\d,.]+ (?:PC|KG|TO|PAL|บาท|วัน|หน้า)(?![A-Za-z]))/;
const words = t => String(t).split(LOAN).flatMap((p, i) => i % 2 ? [p] : cut(p)).filter(Boolean);
function run(t) {
  const icu = new Set(); let n = 0; for (const w of cut(t)) icu.add(n += w.length);
  let at = 0;
  return words(t).map(w => { let split = false; for (let i = 1; i < w.length; i++) if (icu.has(at + i)) split = true; at += w.length; return split && /[\u0E01-\u0E4E]/.test(w) ? `<span class="nb">${w}</span>` : w; }).join('');
}
const nb = t => String(t).split(KEEP).map((p, i) => i % 2 ? `<span class="nb">${esc(p)}</span>` : p.split(/([\u0E01-\u0E4E]+)/).map((q, j) => j % 2 ? run(q) : esc(q)).join('')).join('');
module.exports = { words, nb };
