// Writes breaks.txt: every place where a line of Thai text may end, at any window width, is marked with | (to read after the text has changed).
//   node breaks.js        a break inside a word: add the word to NICE or the phrase to PHR in keep.py, then "npm run words"
const fs=require('fs'),path=require('path'),{pathToFileURL}=require('url'),chromium=require('./browser');
(async()=>{const b=await chromium.launch(),p=await b.newPage({viewport:{width:1440,height:900}});
await p.goto(pathToFileURL(path.join(__dirname,'../Plant-Maintenance-with-SAP-User-Guide.html')).href);await p.evaluate(()=>document.fonts.ready);
const out=await p.evaluate(()=>{
  document.querySelectorAll('.vw[hidden]').forEach(v=>v.hidden=false);
  const blockOf=e=>{while(getComputedStyle(e).display==='inline'&&e.parentElement)e=e.parentElement;return e;},texts=e=>document.createTreeWalker(e,NodeFilter.SHOW_TEXT);
  const blocks=new Set();let n;for(const w=texts(document.body);n=w.nextNode();)if(/[\u0E00-\u0E7F]/.test(n.data)&&!n.parentElement.closest('script,style,svg,.gui,dialog,.vh'))blocks.add(blockOf(n.parentElement));
  // a copy of each block, one pixel wide: the text breaks wherever it can
  const host=document.createElement('div');host.style.cssText='position:absolute;left:0;top:0;width:1px;visibility:hidden';
  const copies=[...blocks].map(q=>{const c=q.cloneNode(true);c.removeAttribute('id');c.querySelectorAll('.vh').forEach(x=>x.remove());
    c.setAttribute('style','display:block!important;position:static!important;float:none!important;width:1px!important;min-width:0!important;max-width:1px!important;height:auto!important;padding:0!important;margin:0 0 9px!important;border:0!important;text-wrap:wrap!important;white-space:'+getComputedStyle(q).whiteSpace+'!important');host.append(c);return c;});
  document.querySelector('main').append(host);const r=document.createRange();
  return copies.map(c=>{let s='',y=null,t;for(const w=texts(c);t=w.nextNode();){if(t.parentElement.closest('svg')||blockOf(t.parentElement)!==c)continue;
    for(let k=0;k<t.length;k++){r.setStart(t,k);r.setEnd(t,k+1);const z=[...r.getClientRects()].pop();if(z&&z.width&&z.height){if(y!==null&&z.bottom>y+8){s+='|';y=z.bottom;}else y=Math.max(y??z.bottom,z.bottom);}s+=t.data[k];}}return s.trim();});});
const lines=[...new Set(out)].filter(s=>s.includes('|')); fs.writeFileSync(path.join(__dirname,'breaks.txt'),lines.join('\n')+'\n'); console.log(`breaks.txt: ${lines.length} lines`); await b.close();})();
