// All redrawn screens in book order, which screen a T-code opens, and the overview section that explains how to read them
const {placed,titles}=require('../../tools/content'),{need}=require('../../tools/source');
const list=['ch0-1-objects','ch2-work-order','ch3-preventive','ch4-processes'].flatMap(f=>require('./'+f));
const by=Object.fromEntries(list.map(s=>[s.id,s]));
// 'iw38' is the first view of the screen iw38, 'iw38:1' its second: views count from 0
const to=(code,t)=>{const [id,v=0]=t.split(':');if(!by[id]||!by[id].views[v]) throw new Error(`${code}: there is no screen ${t} (views count from 0)`);return {id,v:+v};};
// which screen a T-code opens: the first one that lists it, unless the section has its own
const byCode={};
for(const s of list) for(const c of s.codes) if(!byCode[c]) byCode[c]=to(c,`${s.id}:${(s.cv||{})[c]||0}`);
// two codes whose first drawn screen is a special case: open the general one
byCode.IE02=to('IE02','ie02');byCode.IP02=to('IP02','ip41:1');
// sister T-codes open the nearest drawn screen; y says what is different there
const CH='ชื่อหน้าต่างขึ้นต้นด้วย Change',DI='ชื่อหน้าต่างขึ้นต้นด้วย Display และแก้ข้อมูลไม่ได้';
const SIS={
IL02:['il01:1','แก้ Functional Location','หน้าแรกถามแค่รหัสตำแหน่ง จากนั้นเป็นแท็บชุดเดียวกับภาพนี้ '+CH+' การสลับเครื่องอยู่ที่เมนู Structure > Equipment'],
IL03:['il01:1','ดู Functional Location','หน้าแรกถามแค่รหัสตำแหน่ง จากนั้นเป็นแท็บชุดเดียวกับภาพนี้ '+DI],
IE01:['ie02','สร้าง Equipment','หน้าแรกถามวันที่เริ่มใช้ข้อมูลและประเภทเครื่อง จากนั้นเป็นแท็บชุดเดียวกับภาพนี้ ชื่อหน้าต่างขึ้นต้นด้วย Create'],
IE03:['ie02','ดู Equipment','หน้าแรกถามเลขเครื่อง จากนั้นเป็นข้อมูลชุดเดียวกับภาพนี้ '+DI],
IH03:['ih01:1','ดูโครงสร้างของเครื่อง','เริ่มจากเลขเครื่องแทนรหัสตำแหน่ง แล้วแสดงเครื่องย่อยและชิ้นส่วนแบบเดียวกัน'],
IB03:['ib01:1','ดู BOM ของเครื่อง','หน้าแรกถามเลขเครื่อง จากนั้นเป็นรายการเดียวกับภาพนี้ '+DI],
IB11:['ib01','สร้าง BOM ของตำแหน่ง','หน้าแรกถามรหัสตำแหน่งแทนเลขเครื่อง นอกนั้นใกล้เคียงกับภาพนี้'],
IB12:['ib01','แก้ BOM ของตำแหน่ง','หน้าแรกถามรหัสตำแหน่งแทนเลขเครื่อง '+CH],
IB13:['ib01','ดู BOM ของตำแหน่ง','หน้าแรกถามรหัสตำแหน่งแทนเลขเครื่อง '+DI],
CS01:['ib01','สร้าง BOM ของ Material','หน้าแรกถามรหัส Material แทนเลขเครื่อง นอกนั้นใกล้เคียงกับภาพนี้'],
CS02:['ib01','แก้ BOM ของ Material','หน้าแรกถามรหัส Material แทนเลขเครื่อง '+CH],
CS03:['ib01','ดู BOM ของ Material','หน้าแรกถามรหัส Material แทนเลขเครื่อง '+DI],
IW23:['iw21:1','ดูใบแจ้งซ่อม','หน้าแรกถามเลขใบแจ้งซ่อม จากนั้นเป็นช่องชุดเดียวกับภาพนี้ '+DI],
IW25:['iw21:1','บันทึกงานที่ทำแล้ว (M3)','ระบบเลือกประเภท M3 ให้ แท็บและช่องบางส่วนจึงต่างจากภาพนี้ซึ่งเป็น M2'],
IW26:['iw21:1','ขอให้ทำงาน (M1)','ระบบเลือกประเภท M1 ให้ แท็บและช่องบางส่วนจึงต่างจากภาพนี้ซึ่งเป็น M2'],
IW39:['iw38','ดูรายการใบสั่งงาน','หน้าเลือกข้อมูลใช้ช่องชุดเดียวกับภาพนี้ '+DI+' ถ้าจะปล่อยงานหรือปิดงานหลายใบพร้อมกัน ให้ใช้ IW38'],
IW45:['iw41','ยกเลิกการบันทึกชั่วโมง','หน้าแรกถามเลขใบสั่งงานเหมือน IW41 จากนั้นเลือกการบันทึกที่จะยกเลิกแล้วกด Save พิมพ์เหตุผลในหน้าที่เปิดขึ้น แล้วกด Back จึงจะยกเลิกเสร็จ'],
KO8G:['ko88','โอนต้นทุนหลายใบ','ช่อง Order เปลี่ยนเป็น Selection variant คือชุดเงื่อนไขที่ใช้เลือกใบสั่งงาน ส่วนช่องงวดและ Test Run ใช้แบบเดียวกัน'],
KO8GH:['ko88','โอนต้นทุนหลายใบ (S/4HANA)','ช่อง Order เปลี่ยนเป็น Selection variant คือชุดเงื่อนไขที่ใช้เลือกใบสั่งงาน ส่วนช่องงวดและ Test Run ใช้แบบเดียวกัน'],
MCJC:['mcjb','ดู MTTR และ MTBR ของตำแหน่ง','หน้าแรกถามรหัสตำแหน่งแทนเลขเครื่อง รายการที่ได้เป็นแบบเดียวกัน'],
IA02:['ia01:1','แก้ Task List ของเครื่อง','หน้าแรกถามเลขเครื่อง จากนั้นเป็นหน้าจอชุดเดียวกับภาพนี้ '+CH],
IA03:['ia01:1','ดู Task List ของเครื่อง','หน้าแรกถามเลขเครื่อง จากนั้นเป็นหน้าจอชุดเดียวกับภาพนี้ '+DI],
IA05:['ia01','สร้าง Task List ที่ใช้ร่วมกัน','ไม่ผูกกับเครื่องตัวใด นอกนั้นใช้หัวและขั้นตอนแบบเดียวกับภาพนี้'],
IA06:['ia01:1','แก้ Task List ที่ใช้ร่วมกัน','หน้าแรกถามเลขกลุ่มแทนเลขเครื่อง '+CH],
IA07:['ia01:1','ดู Task List ที่ใช้ร่วมกัน','หน้าแรกถามเลขกลุ่มแทนเลขเครื่อง '+DI],
IA11:['ia01','สร้าง Task List ของตำแหน่ง','หน้าแรกถามรหัสตำแหน่งแทนเลขเครื่อง นอกนั้นใช้แบบเดียวกับภาพนี้'],
IA12:['ia01:1','แก้ Task List ของตำแหน่ง','หน้าแรกถามรหัสตำแหน่งแทนเลขเครื่อง '+CH],
IA13:['ia01:1','ดู Task List ของตำแหน่ง','หน้าแรกถามรหัสตำแหน่งแทนเลขเครื่อง '+DI],
IP03:['ip41:1','ดูแผน PM','หน้าแรกถามเลขแผน จากนั้นเป็นข้อมูลชุดเดียวกับภาพนี้ '+DI],
IP42:['ip41:1','สร้างแผน PM แบบ Strategy','หน้าแรกถาม Strategy เพิ่ม แล้วรอบมาจาก Strategy ไม่ต้องใส่เอง นอกนั้นใกล้เคียงกับภาพนี้'],
IP43:['ip41:1','สร้างแผน PM แบบ Multiple Counter','ใส่ได้หลายรอบและหลายมิเตอร์ในแผนเดียว นอกนั้นใกล้เคียงกับภาพนี้'],
IP30H:['ip30','เดินแผน PM หลายแผนใน S/4HANA','ทำงานเดียวกับ IP30 แต่หน้าจอจริงจัดวางต่างจากภาพนี้'],
IK02:['ik11:1','แก้จุดวัด','หน้าแรกถามเลขจุดวัด จากนั้นเป็นข้อมูลชุดเดียวกับภาพนี้ '+CH],
IK03:['ik11:1','ดูจุดวัด','หน้าแรกถามเลขจุดวัด จากนั้นเป็นข้อมูลชุดเดียวกับภาพนี้ '+DI],
IK12:['ik11:2','ยกเลิกการจดมิเตอร์ หรือแก้ข้อความ','หน้าแรกถามเลข Measurement Document จากนั้นเป็นข้อมูลชุดเดียวกับภาพนี้ แต่แก้ได้เฉพาะข้อความและ Processing status ถ้าจดค่าผิด ให้ยกเลิกใบนั้นที่เมนู MeasDocument > Functions > Reversal indicator > Set แล้วจดใหม่ด้วย IK11'],
IK13:['ik11:2','ดูการจดมิเตอร์','หน้าแรกถามเลข Measurement Document จากนั้นเป็นข้อมูลชุดเดียวกับภาพนี้ '+DI]};
// codes that share a drawn screen with another code: what they do, and what is different there
const OWN={IW21:['สร้างใบแจ้งซ่อมทุกประเภท'],IW24:['สร้างใบแจ้งซ่อมเครื่องเสียหรือผิดปกติ (M2)'],IE02:['แก้ข้อมูล Equipment'],IW31:['สร้างใบสั่งงาน'],IW42:['บันทึกชั่วโมง อะไหล่ และสิ่งที่พบในหน้าเดียว'],IK01:['สร้างจุดวัดหรือ Counter'],IW8W:['รับอะไหล่ที่ซ่อมแล้วคืนเข้าคลัง'],
IB02:['แก้ BOM ของเครื่อง','หน้าแรกถามเลขเครื่องเหมือนภาพนี้ จากนั้นแสดงรายการอะไหล่ที่มีอยู่ให้แก้ '+CH],
IW29:['ดูรายการใบแจ้งซ่อม','ใช้หน้าจอชุดเดียวกับภาพนี้ '+DI+' ถ้าหาใบที่ปิดแล้ว ให้ติ๊ก Completed ด้วย'],
IP02:['แก้แผน PM','หน้าแรกถามเลขแผน จากนั้นเป็นแท็บชุดเดียวกับภาพนี้ '+CH]};
const sis=[];
for(const [c,[s,d,y]] of Object.entries(SIS)){if(byCode[c]) throw new Error(`${c} in SIS already opens the screen ${byCode[c].id}`);const {id,v}=byCode[c]=to(c,s);sis.push({t:c,d,i:id,v,y});}
// a sentence or table row that speaks of one special thing opens the view that shows it
const ROW=[['IW38',/ปล่อยพร้อมกัน/,'iw38:1'],['IP10',/จัดนัดใหม่/,'ip10:1'],['IE02',/Data Transfer/,'ie02i:1'],['IW32',/ปิดทางธุรกิจ/,'rel'],['IW32',/ใส่ Settlement Rule/,'srule'],['IW22',/ปิด Task/,'iw22i'],['IE02',/ถอด/,'ie02i'],['IP02',/Scheduling/,'ip41p'],['IP10',/เคยสั่ง Start/,'ip10'],['IW22',/Malfunction End|MTTR/,'iw22i:3'],['IW32',/Item Category/,'iw32:2']].map(([c,re,t])=>[c,re,to(c,t)]);
// the sections in which a code opens another screen than elsewhere
const HERE={'c1-4-1':{IE02:'ie02i'},'c2-4':{IW32:'rel'},'c2-5':{IW22:'iw22i'},'c2-6':{IW32:'teco',IW22:'iw22i'},'c3-4':{IP41:'ip41p',IP02:'ip41p'},'c3-5':{IP10:'ip10:1'},'c4-7':{IW38:'oiob:1'},'c5-5-1':{IE02:'ie02:2'},'src-3':{IP10:'ip10:1'}};
for(const [k,m] of Object.entries(HERE)){need(k,`${Object.keys(m).join(' and ')} there may open another screen than before (HERE in content/screens/index.js)`); for(const c in m) m[c]=to(c,m[c]);}
function screenFor(code,sec,box=''){
  for(const [c,re,x] of ROW) if(c===code&&re.test(box)) return x;
  for(const [k,m] of Object.entries(HERE)) if((sec===k||(sec||'').startsWith(k+'-'))&&m[code]) return m[code];
  return byCode[code]||null;
}
// the list of all screens in the overview, one group for each chapter that has some; a chapter without a name here goes by its title
const PART={c0:'ภาพรวม',c1:'บท 1 โครงสร้างและข้อมูลหลัก',c2:'บท 2 งานซ่อมหนึ่งงาน',c3:'บท 3 งาน PM ตามรอบ',c4:'บท 4 งานเฉพาะทาง'};
const groups=titles.map(([k,t])=>[PART[k]||(/^\d /.test(t)?'บท ':'')+t,list.filter(s=>placed[s.id]===k)]).filter(([,l])=>l.length);
const strip=h=>h.replace(/<[^>]+>/g,'');
const chip=(s,c)=>{const v=(s.cv||{})[c]||0;return `<a class="tc" href="#scr-${s.id}" data-scr="${s.id}"${v?` data-v="${v}"`:''}>${c}</a>`;};
const group=([t,l])=>`<div><p class="ixh">${t}</p><ul class="ix">${l.map(s=>`<li><span>${s.codes.map(c=>chip(s,c)).join(' ')}</span><span>${strip(s.name)}</span></li>`).join('')}</ul></div>`;
const how={id:'c0-5',l:2,t:'หน้าจอ SAP GUI อ่านอย่างไร',html:`<h3 id="c0-5">หน้าจอ SAP GUI อ่านอย่างไร</h3>
<p>คู่มือนี้มีภาพจำลองหน้าจอของ T-code หลัก วางไว้ตรงขั้นตอนที่ใช้จริง เลขสีส้มบนภาพตรงกับคำอธิบายใต้ภาพ ส่วน T-code สีน้ำเงินในเนื้อหา กดแล้วเปิดหน้าจอของคำสั่งนั้นขึ้นมาดูได้ ถ้าคำสั่งนั้นใช้หน้าจอเดียวกับคำสั่งอื่น เช่น IL02 กับ IL01 จะมีบรรทัดบอกว่าต่างกันตรงไหน</p>
<p>ภาพทั้งหมดวาดขึ้นใหม่เพื่อการเรียนรู้ ไม่ใช่ภาพถ่ายหน้าจอจริง ชื่อช่องเป็นภาษาอังกฤษตาม SAP แต่ตำแหน่งช่อง สี และปุ่มอาจต่างจากระบบของคุณ เพราะขึ้นกับรุ่น ธีม และค่าที่บริษัทตั้งไว้ ข้อมูลในช่องเป็นตัวอย่างสมมติ</p><figure data-screen="easy"></figure>
<p>ภาพใช้หน้าตาแบบคลาสสิก ปุ่มแยกเป็นสองแถบ แถบบนเหมือนกันทุกหน้าจอ แถบล่างเปลี่ยนไปตาม T-code และบางหน้าจอไม่มี ถ้าทุกหน้าจอของคุณมีแถบปุ่มแถบเดียว แปลว่าใช้ธีมรุ่นใหม่ เช่น Belize, Quartz หรือ Horizon ชื่อช่องและแท็บยังเหมือนในภาพ ส่วนปุ่มและเมนูให้หาตามนี้:</p>
<ul>
<li>ปุ่มที่ล้นแถบจะไปอยู่ใต้ปุ่ม More</li>
<li>ถ้าเป็น S/4HANA ปุ่มสำคัญ เช่น Save และ Execute มักอยู่มุมขวาล่างของหน้าต่าง</li>
<li>แถบเมนูยังอยู่บนสุดเหมือนในภาพ ยกเว้นเมื่อตั้งค่าให้ย้ายไปใต้ปุ่ม More หรือเปิด SAP ผ่านเบราว์เซอร์</li>
</ul>
<h4 id="c0-5-1">หน้าจอที่มีในเล่ม</h4>
<div class="ixg">${groups.map(group).join('')}</div>`};
module.exports={list,screenFor,how,sis,own:OWN};
