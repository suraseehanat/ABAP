// Builds ../Plant-Maintenance-with-SAP-User-Guide.html, one file with everything inside: fonts, styles, diagrams, screens, behaviour.
//   node build.js          write the file
//   node build.js --words  let keep.py look for Thai words that must stay on one line first
//   node build.js --runs   only list the stretches of Thai letters in the page (read by keep.py)
//   node build.js --same   write nothing, end with 1 if the stored file differs from what the sources give now (used by check.js)
const fs=require('fs'),path=require('path');
// a slip in the sources: only the message, not the way through the scripts
process.on('uncaughtException',e=>{console.error('\nSTOPPED, the guide was not rebuilt:\n'+String(e.stack||e).split(/\n\s+at /)[0]);process.exit(1);});
if(process.argv.includes('--words')){
  const run=(py,args,o)=>require('child_process').spawnSync(py,args,{cwd:__dirname,...o}).status===0;
  const py=['python3','python','py'].find(p=>run(p,['-c','import pythainlp'])); // the name differs between Windows and the others
  if(!py){console.log('This needs Python 3.10 or newer with PyThaiNLP, see README.md: python -m pip install -r requirements.txt');process.exit(1);}
  if(!run(py,['keep.py'],{stdio:'inherit'})) process.exit(1);
}
const {closed,notes}=require('./source'),{build,placed,esc}=require('./content');
const hero=require('./hero'),sprite=require('./icons'),S=require('../content/screens');
const rd=f=>fs.readFileSync(path.join(__dirname,f),'utf8');
const F=path.join(__dirname,'node_modules/@fontsource');
const TH='U+0E01-0E5B,U+200C-200D,U+25CC',LA='U+0000-00FF,U+0131,U+0152-0153,U+02BB-02BC,U+02C6,U+02DA,U+02DC,U+2000-206F,U+20AC,U+2122,U+2191,U+2193,U+2212,U+2215,U+FEFF,U+FFFD';
const face=(fam,pkg,w)=>['latin','thai'].map(sub=>{const b=fs.readFileSync(`${F}/${pkg}/files/${pkg}-${sub}-${w}-normal.woff2`).toString('base64');return `@font-face{font-family:"${fam}";font-weight:${w};font-style:normal;font-display:swap;src:url(data:font/woff2;base64,${b}) format("woff2");unicode-range:${sub==='thai'?TH:LA}}`;}).join('');
const fonts=[['Bai','bai-jamjuree',600],['Bai','bai-jamjuree',700],['Plex Looped','ibm-plex-sans-thai-looped',400],['Plex Looped','ibm-plex-sans-thai-looped',500],['Plex Looped','ibm-plex-sans-thai-looped',600],['Plex Thai','ibm-plex-sans-thai',400],['Plex Thai','ibm-plex-sans-thai',500],['Plex Thai','ibm-plex-sans-thai',700]].map(a=>face(...a)).join('\n');
const min=c=>c.replace(/\/\*[^]*?\*\//g,'').replace(/\s*\n\s*/g,'').trim();

// ---- one redrawn screen: heading, optional view switch, window + numbered explanations
function screen(s){
  for(const h of [s.name,...s.views.flatMap(v=>[v.lead||'',...v.notes])]) closed(h,()=>`content/screens, screen ${s.id}, "${h.slice(0,50)}"`);
  const many=s.views.length>1;
  const head=`<div class="scr-h">${s.codes.length?`<span class="tcs">${s.codes.map(c=>`<span class="tcb">${c}</span>`).join('')}</span>`:''}<span class="hd">${s.name}</span><span class="sim">${s.sk?'ภาพจำลองแบบย่อ':'ภาพจำลอง'}</span>${many?`<div class="seg" role="tablist" aria-label="มุมมองของ ${s.codes[0]||s.plain}">${s.views.map((v,k)=>`<button type="button" role="tab" aria-selected="${k===0}">${v.t}</button>`).join('')}</div>`:''}</div>`;
  const views=s.views.map(v=>{
    const used=new Set([...v.gui.matchAll(/data-n="(\d+)"/g)].map(m=>+m[1])),notes=v.notes.map((_,k)=>k+1);
    const miss=notes.filter(n=>!used.has(n)),extra=[...used].filter(n=>!notes.includes(n)); if(miss.length||extra.length) throw new Error(`${s.id}/${v.t}: notes without marker ${miss}, markers without note ${extra}`);
    return `<div class="vw"${many?` role="tabpanel" aria-label="${v.t}"`:''}>${many?`<div class="vt">${v.t}</div>`:''}${v.lead?`<p class="lead">${v.lead}</p>`:''}${v.sk?'<p class="lead">ภาพนี้วาดแบบย่อ แสดงเฉพาะช่องหลัก ชื่อและตำแหน่งช่องในระบบจริงอาจต่างไป</p>':''}<div class="gw" tabindex="0" role="group" aria-label="ภาพจำลองหน้าจอ ${s.codes[0]||''} ${v.t||s.plain||''}"><!--g-->${v.gui}<!--/g--></div><ol class="nt">${v.notes.map((n,k)=>`<li data-n="${k+1}">${n}</li>`).join('')}</ol></div>`;}).join('');
  return `<figure class="scr${many?'':' one'}" id="scr-${s.id}" aria-label="${esc((s.codes.join(' ')+' '+(s.plain||'')).trim())}">${head}${views}</figure>`;
}
const rest=new Set(S.list.map(s=>s.id));
const {chapters,index}=build(S.screenFor,(key,$,R)=>{
  if(key==='c0') R.append(closed(S.how.html,i=>`content/screens/index.js, "${S.how.html.slice(i,i+50).split('\n')[0]}"`));
  R.find('figure[data-screen]').each((_,f)=>{
    const id=$(f).attr('data-screen'),s=S.list.find(x=>x.id===id);
    if(!rest.delete(id)) throw new Error(`<figure data-screen="${id}"> in the text: ${s?'this screen already stands at another place':'there is no such screen in content/screens'}`);
    $(f).replaceWith(screen(s));
  });
});
if(rest.size) throw new Error(`content/guide-text.html has no <figure data-screen="..."> for: ${[...rest].join(', ')}`);
// ---- chapter openings
const arrow='<svg viewBox="0 0 220 120" preserveAspectRatio="xMaxYMid meet" aria-hidden="true"><path d="M20 48h52V30l44 30-44 30V72H20zM124 48h40V30l44 30-44 30V72h-40z" fill="#fff" opacity=".16"/></svg>';
const asks=chapters[0].asks,lead=chapters[0].lead;
const NAV={c0:'ภาพรวม'}; for(const c of chapters) if(!/^\d /.test(c.title)) NAV[c.key]=NAV[c.key]||c.title;
// app.js takes the name of a chapter from its id (c2: บท 2); where the title says something else, it gets the name from here
const name=c=>NAV[c.key]||'บท '+c.title[0],other=chapters.filter(c=>name(c)!==({c0:'ภาพรวม',src:'แหล่งข้อมูล'}[c.key]||'บท '+c.key[1]));
const app=rd('app.js').replace("w=c.id==='c0'?",m=>'w='+other.map(c=>`c.id===${JSON.stringify(c.key)}?${JSON.stringify(name(c))}:`).join('')+m.slice(2));
const chips=key=>{const l=key==='c0'?[]:S.list.filter(s=>placed[s.id]===key); return l.length?`<p class="scl"><span>หน้าจอจำลองในบทนี้ (กดแล้วเลื่อนไปที่ภาพ)</span> ${l.map(s=>`<a class="tc" href="#scr-${s.id}">${[s.codes[0],s.short].filter(Boolean).join(' ')||s.plain||s.name}</a>`).join(' ')}</p>`:'';};
const body=chapters.map(c=>{
  const m=c.title.match(/^(\d) (.*)$/); if(m&&!asks[c.title]) throw new Error(`content/guide-text.html: the table under "เริ่มอ่านตรงไหน" has no row for the chapter "${c.title}": write the same chapter name there`);
  const band=m?`<header class="band"><span class="no" aria-hidden="true">${m[1]}</span><div><h2><span class="vh">บท ${m[1]} </span>${m[2]}</h2><p>${asks[c.title]}</p></div>${arrow}</header>`:c.key==='c0'?'<h2 class="vh">ภาพรวม</h2>':`<header class="band"><span></span><div><h2>${c.title}</h2></div>${arrow}</header>`;
  return `<section class="ch" id="${c.key}">${band}${chips(c.key)}${c.html}</section>`;
}).join('\n');
const nav=chapters.map(c=>{const m=c.title.match(/^(\d) (.*)$/);const t=m?m[2]:NAV[c.key];
  const subs=c.toc.concat(c.key==='c0'?S.how:[]).filter(t=>t.l===2);
  return `<li data-c="${c.key}"><a href="#${c.key}"><b>${m?m[1]:'<i></i>'}</b>${t}</a><ol>${subs.map(s=>`<li><a href="#${s.id}">${esc(s.t)}</a></li>`).join('')}</ol></li>`;}).join('');
// ---- search data
const seen=new Set();const ix=[];
// one entry per code with its own meaning, then one more for every other screen of the same code (m keeps those below)
const own=S.own,put=(c,s,v,m)=>{const [d,y]=own[c]||[];ix.push({k:'s',t:c,d:m?s.name.replace(/<[^>]+>/g,''):d||s.plain||s.name,i:s.id,...(v?{v}:{}),...(m?{m:1}:y?{y}:{})});};
for(const s of S.list) for(const c of s.codes){if(!seen.has(c)){const x=S.screenFor(c,'');put(c,S.list.find(z=>z.id===x.id),x.v);seen.add(c);}}
for(const s of S.list) for(const c of s.codes){const x=S.screenFor(c,'');if(x.id!==s.id) put(c,s,(s.cv||{})[c]||0,1);}
for(const x of S.sis){ix.push({k:'s',t:x.t,d:x.d,i:x.i,...(x.v?{v:x.v}:{}),y:x.y});seen.add(x.t);}
for(const c of chapters) ix.push({k:'h',t:NAV[c.key]||'บท '+c.title,d:'สารบัญ',i:c.key});
for(const c of chapters) for(const t of c.toc) ix.push({k:'h',t:t.t,d:name(c),i:t.id});
const TD={IL05:'แก้รายการ Functional Location',IH06:'ดูรายการ Functional Location',IE05:'แก้รายการ Equipment',IH08:'ดูรายการ Equipment',IK08:'แก้รายการจุดวัด (Measuring Point)',IK07:'ดูรายการจุดวัด (Measuring Point)',IK34:'จดค่าหลายจุดวัดในครั้งเดียว (Measurement Document)',IK18:'แก้รายการค่าที่วัด (Measurement Document)',IK17:'ดูรายการค่าที่วัด (Measurement Document)',IR01:'สร้าง Work Center',IR02:'แก้ Work Center',IR03:'ดู Work Center',IW37N:'แก้รายการ Operation',IW49N:'ดูรายการ Operation',CM33:'ดูภาระงานของทีมแบบกราฟ',IPMD:'สร้างหรือแก้ใบอนุญาต (Permit)',IPM2:'ออกใบอนุญาต (Permit) ให้ใบสั่งงาน',IW44:'บันทึกชั่วโมงหลายรายการ',IW48:'บันทึกชั่วโมงหลายรายการ',IW47:'ดูรายการบันทึกชั่วโมง',IA08:'แก้รายการ Task List',IA09:'ดูรายการ Task List',IP12:'ดู Strategy',IP15:'แก้รายการแผน',IP16:'ดูรายการแผน',IP04:'สร้าง Maintenance Item',IP05:'แก้ Maintenance Item',IP06:'ดู Maintenance Item',IP17:'แก้รายการ Maintenance Item',IP18:'ดูรายการ Maintenance Item',IP19:'ดูนัดล่วงหน้าแบบกราฟ',IP24:'ดูนัดล่วงหน้าแบบรายการ',ME21N:'สั่งซื้องานจ้าง',MIRO:'รับใบแจ้งหนี้งานจ้าง'};
for(const x of index){ if(x.k==='t'&&(seen.has(x.t)||seen.has('t'+x.t))) continue; if(x.k==='t') seen.add('t'+x.t); if(x.k==='t'&&TD[x.t])x.d=TD[x.t]; ix.push(x);}
const cf=(id,ph,nm)=>`<form class="cf" role="search" aria-label="${nm}" autocomplete="off"><div class="cf-b"><button type="submit" aria-label="ค้นหา"><svg aria-hidden="true" viewBox="0 0 16 16"><use href="#i-ok"/></svg></button><input id="${id}" type="text" role="combobox" aria-expanded="false" aria-controls="${id}-l" aria-autocomplete="list" aria-label="พิมพ์ T-code หรือคำที่ต้องการ" placeholder="${ph}" autocapitalize="characters" spellcheck="false"></div><ul class="cf-l" id="${id}-l" role="listbox" hidden></ul><span class="vh" role="status"></span></form>`;
const tags=hero.TAGS.map(t=>`<li data-n="${t.n}" class="${t.c||''}" style="--lx:${t.lx}%;--ly:${t.ly}%">${t.t}<small>${t.s}</small></li>`).join('');
const html=`<!DOCTYPE html>
<html lang="th">
<head>
<meta charset="utf-8">
<meta name="viewport" content="width=device-width,initial-scale=1">
<title>Plant Maintenance with SAP – Business User Guide</title>
<meta name="description" content="คู่มือ SAP PM ภาษาไทย พร้อม Flow Diagram และหน้าจอจำลอง SAP GUI">
<script>document.documentElement.classList.add('js')</script>
<style>
${fonts}
${min(rd('tokens.css'))}
${min(rd('page.css'))}
${min(rd('gui.css'))}
</style>
</head>
<body>
<a class="skip" href="#main">ข้ามไปที่เนื้อหา</a>
${sprite}
<header class="hero"><div class="hero-in">
<div class="hero-tx"><h1>Plant Maintenance with SAP <span>Business User Guide</span></h1>
<p>${esc(lead)}</p>
${cf('q1','พิมพ์ T-code เช่น IW32','ค้นหาในเล่ม')}
<p class="cf-h">พิมพ์ T-code เพื่อดูหน้าจอจำลอง หรือพิมพ์คำที่อยากค้นในเล่ม</p>
</div>
<div class="rig"><div class="rig-i">${hero.svg}<ul class="tags" aria-label="ตัวอย่างที่ใช้ทั้งเล่ม">${tags}</ul></div></div>
</div></header>
<div class="shell">
<nav class="side" aria-label="สารบัญ">${cf('q2','T-code หรือคำค้น','ค้นหาจากสารบัญ')}<button type="button" class="navb" aria-expanded="false" aria-controls="nav">สารบัญ</button><ol class="pipe" id="nav">${nav}</ol></nav>
<main id="main">
${body}
</main>
</div>
<footer class="foot">Plant Maintenance with SAP – Business User Guide ฉบับธันวาคม 2026 ข้อมูลโรงงานและหน้าจอเป็นตัวอย่างสมมติ คู่มือนี้ไม่ใช่เอกสารของ SAP ชื่อ SAP และชื่อผลิตภัณฑ์เป็นเครื่องหมายการค้าของ SAP SE</footer>
<dialog id="peek" aria-label="หน้าจอจำลอง" aria-describedby="peek-s"><div class="pk-h"><a id="peek-a" href="#">ไปอ่านในบท</a><button type="button" id="peek-x">ปิด</button></div><p id="peek-s" hidden></p><div id="peek-b" tabindex="-1"></div></dialog>
<script type="application/json" id="ix">${JSON.stringify(ix).replace(/</g,'\\u003c')}</script>
<script>${app}</script>
</body>
</html>`;
if(html.includes('\uFFFD')) throw new Error('a file in content/ or tools/ is not saved as UTF-8, so its Thai letters cannot be read: open the file you changed and save it again with the encoding UTF-8');
// ---- Thai has no spaces: keep words, codes, dates and "30 วัน" on one line
// thai-words.json (made by keep.py): stretch of Thai letters -> [[parts to keep whole],length of a leading unit word], or 0
const WORDS=process.argv.includes('--runs')?{}:JSON.parse(rd('thai-words.json')),runs=new Set(),unknown=new Set();
const RE_DAY=/\d{1,2}(?:–\d{1,2})? (?:ม\.ค\.|ก\.พ\.|มี\.ค\.|เม\.ย\.|พ\.ค\.|มิ\.ย\.|ก\.ค\.|ส\.ค\.|ก\.ย\.|ต\.ค\.|พ\.ย\.|ธ\.ค\.)(?: \d{4})?/g,RE_HY=/(?<![\w-])[A-Za-z0-9]+(?:-[A-Za-z0-9]+)+(?![\w-])/g,RE_TH=/[\u0E00-\u0E7F]+/g;
function keepText(t){
  const at=[];
  for(const m of t.matchAll(RE_DAY)) at.push([m.index,m.index+m[0].length]);
  for(const m of t.matchAll(/(?:ต่าง|เรื่อย) ๆ|(?:บท|ข้อ|ขั้นที่) \d+|\d{1,2}:\d{2} น\.|SAP (?:GUI|PM|ECC|Help|Fiori)(?![\w-])|[=÷×+] \d[\d,.]*%?/g)) at.push([m.index,m.index+m[0].length]);
  for(const m of t.matchAll(RE_HY)) if(m[0].length<=16) at.push([m.index,m.index+m[0].length]);
  for(const m of t.matchAll(RE_TH)){
    runs.add(m[0]); const k=WORDS[m[0]]; if(!k){if(k===undefined) unknown.add(m[0]); continue;}
    for(const [a,b] of k[0]) at.push([m.index+a,m.index+b]);
    if(k[1]){const p=t.slice(0,m.index).match(/(?:^|[^\d,.A-Za-z])(\d[\d,.]*%? )$/);if(p) at.push([m.index-p[1].length,m.index+k[1]]);}
  }
  if(!at.length) return t;
  at.sort((a,b)=>a[0]-b[0]); const u=[];
  for(const r of at){const l=u[u.length-1]; if(l&&r[0]<l[1]) l[1]=Math.max(l[1],r[1]); else u.push([...r]);}
  let o='',p=0; for(const [a,b] of u){o+=t.slice(p,a)+'<span class="w">'+t.slice(a,b)+'</span>';p=b;} return o+t.slice(p);
}
function keepWords(h){
  let skip=0;
  return h.replace(/<!--(\/?)g-->|<(\/?)(svg|script|style|title|textarea)\b(?:"[^"]*"|[^">])*>|<(?:"[^"]*"|[^">])+>|[^<]+/g,(m,g,cl,tag)=>{ // a ">" inside quotes does not end a tag
    if(m==='<!--g-->'||m==='<!--/g-->'){skip+=g?-1:1;return '';} if(m.startsWith('<!--')) return '';
    if(tag){skip+=cl?-1:1;return m;}
    if(m[0]==='<'||skip) return m;
    return keepText(m);
  });
}
// "IW32 / IW33" and "(IB01 / IB02)" stay together
const GROUP=/\(?<(a|span) class="tc"[^>]*>[^<]*<\/\1>(?: \/ <(a|span) class="tc"[^>]*>[^<]*<\/\2>){1,2}\)?/g;
const cutAt=html.indexOf('</head>'),done=html.slice(0,cutAt)+keepWords(html.slice(cutAt).replace(GROUP,'<span class="w">$&</span>'));
if(process.argv.includes('--runs')) console.log(JSON.stringify([...runs]));
else{
  const f=path.join(__dirname,'../Plant-Maintenance-with-SAP-User-Guide.html');
  if(process.argv.includes('--same')) process.exit(fs.existsSync(f)&&fs.readFileSync(f,'utf8')===done?0:1);
  fs.writeFileSync(f,done);
  console.log(`${path.relative(process.cwd(),f)}: ${Math.round(Buffer.byteLength(done)/1024)} KB, ${chapters.length} chapters, ${(done.match(/class="dg"/g)||[]).length} diagrams, ${S.list.length} screens, ${ix.length} search entries`);
  notes.forEach(n=>console.log(n));
  if(unknown.size) console.log(`${unknown.size} stretches of Thai text are new, their words may be cut at a line end. Run "npm run words".`);
}
