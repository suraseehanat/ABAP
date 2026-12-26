// Building blocks for redrawn SAP GUI screens (plain HTML, no images).
const esc=s=>String(s).replace(/&/g,'&amp;').replace(/</g,'&lt;').replace(/>/g,'&gt;');
const N=n=>n?`<b class="n">${n}</b>`:'';
const hit=n=>n?` data-n="${n}"`:'';
const ic=(k,cls='')=>`<svg class="ic ${cls}" aria-hidden="true" viewBox="0 0 16 16"><use href="#i-${k}"/></svg>`;
// value boxes
const box_=(v,o,ro)=>{const c=['i'];if(ro)c.push('ro');for(const k of['dd','f4','num','foc','tall','mono'])if(o[k])c.push(k);if(o.n)c.push('hit');return `<span class="${c.join(' ')}" style="--w:${o.w||10}"${hit(o.n)}>${N(o.n)}${v===''||v==null?'&#8203;':esc(v)}</span>`;};
const i=(v,o={})=>box_(v,o,false);
const r=(v,o={})=>box_(v,o,true);
const t=(v,o={})=>`<span class="d${o.n?' hit':''}"${hit(o.n)}>${N(o.n)}${esc(v)}</span>`;
const cb=(l,on,o={})=>`<span class="cb${o.n?' hit':''}"${hit(o.n)}>${N(o.n)}<u class="${on?'on':''}"></u>${esc(l)}</span>`;
const rb=(l,on,o={})=>`<span class="cb rb${o.n?' hit':''}"${hit(o.n)}>${N(o.n)}<u class="${on?'on':''}"></u>${esc(l)}</span>`;
const btn=(l,o={})=>`<span class="bt${o.pri?' pri':''}${o.n?' hit':''}"${hit(o.n)}>${N(o.n)}${o.i?ic(o.i,o.c||''):''}${l?esc(l):''}</span>`;
// one labelled line; a trailing * marks a required field
const row=(label,...cells)=>{const req=/\*$/.test(label);const l=label.replace(/\*$/,'');return `<div class="f"><span class="l">${esc(l)}${req?'<em>*</em>':''}</span>${cells.join('')}</div>`;};
const line=(...cells)=>`<div class="f">${cells.join('')}</div>`;
const box=(title,rows,o={})=>`<div class="bx${o.n?' hit':''}" style="--lw:${o.lw||104}px${o.grow?`;flex:${o.grow} 1 0`:''}"${hit(o.n)}>${N(o.n)}${title?`<div class="bh">${esc(title)}</div>`:''}<div class="bb">${rows.join('')}</div></div>`;
const cols=(...a)=>`<div class="cs">${a.join('')}</div>`;
const area=(rows,o={})=>`<div class="ar" style="--lw:${o.lw||104}px">${rows.join('')}</div>`;
// table control: cols=[{t,w,a,ro}], rows=[[cell,...]]; a cell is text or {v,n,b,h}; h = ready HTML
const grid=(cs,rows,o={})=>`<div class="tb-w"><table class="tb"><thead><tr>${cs.map(c=>`<th${c.w?` style="width:${c.w}px"`:''} class="${c.a||''}${c.n?' hit':''}"${hit(c.n)}>${N(c.n)}${c.t?esc(c.t):`<span class="vh">${esc(c.vh)}</span>`}</th>`).join('')}</tr></thead><tbody>${rows.map(rw=>`<tr${rw.sel?' class="sel"':''}>${(rw.c||rw).map((x,k)=>{const c=cs[k]||{};const q=(x&&typeof x==='object')?x:{v:x};return `<td class="${c.a||''}${c.ro||q.ro?' ro':''}${q.n?' hit':''}${q.b?' b':''}"${hit(q.n)}${q.span?` colspan="${q.span}"`:''}>${N(q.n)}${q.h!=null?q.h:(q.v===''||q.v==null?'&#8203;':esc(q.v))}</td>`;}).join('')}</tr>`).join('')}${o.blank?Array.from({length:o.blank},()=>`<tr>${cs.map(c=>`<td class="${c.ro?'ro':''}">&#8203;</td>`).join('')}</tr>`).join(''):''}</tbody></table></div>`;
// SAP tab strip; go = {tab name: view index} for tabs that are drawn too
const tabs=(list,on,go={},o={})=>`<div class="ts">${list.map(x=>{const k=x===on;const v=go[x];return `<span class="tab${k?' on':''}${v!=null&&!k?' go':''}${o.n&&o.n[x]?' hit':''}"${v!=null&&!k?` data-go="${v}"`:''}${hit(o.n&&o.n[x])}>${N(o.n&&o.n[x])}${esc(x)}</span>`;}).join('')}</div>`;
const pane=(...b)=>`<div class="pn">${b.join('')}</div>`;
const tree=(rows)=>`<div class="tr">${rows.map(x=>`<div class="tn${x.sel?' sel':''}${x.n?' hit':''}" style="--d:${x.d||0}"${hit(x.n)}>${N(x.n)}<i class="${x.o==null?'leaf':x.o?'open':'shut'}"></i>${ic(x.i||(x.o==null?'node':'fold'))}<span>${esc(x.t)}</span>${x.s?`<small>${esc(x.s)}</small>`:''}</div>`).join('')}</div>`;
const STD=[['ok','g'],'cmd','|',['save','b'],'|',['back','g'],['exit','y'],['stop','r'],'|',['print'],['find'],['findn'],'|',['pg1'],['pgu'],['pgd'],['pge'],'|',['win'],['help','b']];
function win(w){
  const s=w.std||{};
  const std=STD.map(x=>{if(x==='|')return '<i class="sp"></i>';if(x==='cmd')return `<span class="cmd${s.cmd?' hit':''}"${hit(s.cmd)}>${N(s.cmd)}${esc(w.cmd||'')}<i></i></span>`;const n=s[x[0]];return `<span class="tbn${n?' hit':''}"${hit(n)}>${N(n)}${ic(x[0],x[1]||'')}</span>`;}).join('');
  const app=(w.app||[]).map(a=>a==='|'?'<i class="sp"></i>':typeof a==='string'?`<span class="ab">${esc(a)}</span>`:`<span class="ab${a.n?' hit':''}"${hit(a.n)}>${N(a.n)}${a.i?ic(a.i,a.c||''):''}${a.t?esc(a.t):''}</span>`).join('');
  const m=w.msg;
  return `<div class="gui"${w.minw?` style="min-width:${w.minw}px"`:''}>`+
   `<div class="gm"><span class="gmi">${ic('menu')}</span>${(w.menu||[]).map(x=>{const q=typeof x==='string'?{t:x}:x;const op=w.open&&w.open.on===q.t;return `<span class="${[q.n?'hit':'',op?'open':''].join(' ').trim()}"${hit(q.n)}>${N(q.n)}${esc(q.t)}</span>`;}).join('')}<span class="wc"><i></i><i></i><i></i></span></div>`+
   `<div class="gs">${std}</div><div class="gt">${esc(w.title)}</div>`+
   (app?`<div class="ga">${app}</div>`:'')+
   `<div class="gb${w.pop?' dim':''}"${w.minh?` style="min-height:${w.minh}px"`:''}><div class="gbi">${w.body||''}</div>${w.pop?pop(w.pop):''}</div>`+
   `<div class="gx"><span class="ms${m?' '+(m.k||'s'):''}${m&&m.n?' hit':''}"${hit(m&&m.n)}>${m?N(m.n)+ic(m.k==='e'?'err':m.k==='w'?'warn':m.k==='i'?'info':'okc')+esc(m.t):''}</span><span class="sy">${esc(w.tc||'')}<i></i>S4D (1) 100<i></i>INS</span></div>${w.open?menuPop(w.open.levels,{x:w.open.x==null?26:w.open.x}):''}</div>`;
}
const pop=p=>`<div class="pp" style="width:${p.w||360}px"><div class="ph">${esc(p.title)}<span class="wc"><i></i></span></div><div class="pb" style="--lw:${p.lw||130}px">${p.body.join('')}</div><div class="pf">${(p.btn||[]).join('')}</div></div>`;
// open menu hanging from the menu bar: win({open:{on:'Order',levels:[{items:[{t,sub,on,off,n}],top}]}})
const menuPop=(levels,o={})=>`<div class="mn" style="left:${o.x||0}px">${levels.map((lv,k)=>`<div class="ml" style="margin-top:${lv.top||0}px">${lv.items.map(a=>`<span class="mi${a.on?' on':''}${a.sub?' sub':''}${a.off?' off':''}${a.n?' hit':''}"${hit(a.n)}>${N(a.n)}${esc(a.t)}</span>`).join('')}</div>`).join('')}</div>`;
module.exports={esc,i,r,t,cb,rb,btn,ic,row,line,box,cols,area,grid,tabs,pane,tree,win,pop,menuPop};
