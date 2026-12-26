(()=>{
const $=(s,r=document)=>r.querySelector(s),$$=(s,r=document)=>[...r.querySelectorAll(s)];
const IX=JSON.parse($('#ix').textContent),peek=$('#peek'),SIS={};IX.forEach(x=>{if(x.y)SIS[x.t]=x;});
// several views of one screen
function show(scr,k){$$('.vw',scr).forEach((v,j)=>v.hidden=j!==k);$$('.seg button',scr).forEach((b,j)=>{b.setAttribute('aria-selected',j===k);b.tabIndex=j===k?0:-1;});}
function ready(root){$$('.scr',root).forEach(s=>{if($('.seg',s))show(s,0);});}
ready(document);
document.addEventListener('click',e=>{
  const b=e.target.closest('.seg button');if(b){show(b.closest('.scr'),$$('.seg button',b.parentNode.parentNode).indexOf(b));return;}
  const g=e.target.closest('[data-go]');if(g){show(g.closest('.scr'),+g.dataset.go);return;}
  const a=e.target.closest('a[data-scr]');
  if(a&&!e.metaKey&&!e.ctrlKey&&!e.shiftKey&&peek.showModal){e.preventDefault();open(a.dataset.scr,+a.dataset.v||0,a.textContent.trim());return;}
  const n=e.target.closest('#nav a');if(n)side(false);
  if(e.target===peek)peek.close();
});
document.addEventListener('keydown',e=>{const b=e.target.closest&&e.target.closest('.seg button');if(!b||!/^Arrow(Left|Right)$/.test(e.key))return;const all=$$('.seg button',b.closest('.scr'));const k=(all.indexOf(b)+(e.key==='ArrowRight'?1:-1)+all.length)%all.length;show(b.closest('.scr'),k);all[k].focus();});
// marker <-> explanation
let lit=[];
const light=e=>{const h=e.target.closest&&e.target.closest('[data-n]');lit.forEach(x=>x.classList.remove('lit'));lit=[];if(!h)return;const v=h.closest('.vw');if(!v)return;lit=$$(`[data-n="${h.dataset.n}"]`,v);lit.forEach(x=>x.classList.add('lit'));};
document.addEventListener('pointerover',light);
// on a narrow screen a tap on an explanation brings its number into view, and a tap on a number its explanation
document.addEventListener('click',e=>{const h=e.target.closest('.vw [data-n]'),v=h&&h.closest('.vw'),g=v&&$('.gw',v);if(!g||g.scrollWidth<=g.clientWidth+2)return;const m=$(`[data-n="${h.dataset.n}"]`,h.closest('.nt')?g:$('.nt',v));if(m)($('.n',m)||m).scrollIntoView({block:'nearest',inline:'center',behavior:matchMedia('(prefers-reduced-motion:reduce)').matches?'auto':'smooth'});});
// a T-code in the text opens its screen on top of the page
let at=null,back=null,quiet=false,y0=null,next='';
function open(id,v,code){const f=document.getElementById('scr-'+id);if(!f)return;const c=f.cloneNode(true);c.removeAttribute('id');$('#peek-b').replaceChildren(c);if($('.seg',c))show(c,v||0);at=f;const y=SIS[code],q=$('#peek-s');q.hidden=!y;q.textContent='';if(y){const b=document.createElement('b');b.textContent=code;q.replaceChildren(b,' '+y.d+' '+y.y);}$('#peek-a').href='#scr-'+id;$('#peek-a').textContent='ไปอ่านในบท';peek.setAttribute('aria-label','หน้าจอจำลอง '+code+' '+$('.hd',c).textContent);if(!peek.open){y0=scrollY;try{history.scrollRestoration='manual';history.pushState({peek:1},'');}catch(e){}peek.showModal();$('#peek-b').focus({preventScroll:true});}peek.scrollTop=0;}
// Back closes the window; however it is closed, the page stays where the reader left it
const mine=()=>history.state&&history.state.peek;
addEventListener('popstate',()=>{if(peek.open)peek.close();setTimeout(()=>{history.scrollRestoration='auto';if(next){location.hash=next;next='';}});});
peek.addEventListener('close',()=>{if(mine())history.back();if(y0!==null&&scrollY!==y0)scrollTo(0,y0);if(back&&matchMedia('(pointer:fine)').matches){quiet=true;back.focus({preventScroll:true});back.select();quiet=false;}back=null;});
$('#peek-x').onclick=()=>peek.close();$('#peek-a').onclick=e=>{back=y0=null;if(mine()){e.preventDefault();next=e.currentTarget.hash;}const k=$$('#peek-b .vw').findIndex(x=>!x.hidden);if(at&&$('.seg',at))show(at,k);peek.close();};
// command field: a T-code opens the screen, any other word finds a heading or a term
const norm=s=>s.toLowerCase().replace(/^\/[no]/,'').trim().replace(/^(close( work| maintenance)? orders?|ปิดออเดอร์)$/,'ปิดงาน');
let SEC=null;const secs=()=>SEC=SEC||$$('.ch').flatMap(c=>{const o=[],w=c.id==='c0'?'ภาพรวม':c.id==='src'?'แหล่งข้อมูล':'บท '+c.id[1];let h=null;for(const n of c.children){if(/^H[34]$/.test(n.tagName))o.push(h={k:'x',t:n.textContent,i:n.id,d:'พบในเนื้อหา '+w,x:n.textContent.toLowerCase()});else if(h)h.x+=' '+n.textContent.toLowerCase();}return o;});
const cnt=(s,q)=>{let n=0;for(let i=s.indexOf(q);i>=0;i=s.indexOf(q,i+1))if(!i||!/[เ-ไ]/.test(s[i-1])||!/^[ก-ฮ]/.test(q))n++;return n;};
function find(q){q=norm(q);if(!q)return[];const s=[],ws=q.split(/\s+/);for(const x of IX){const t=x.t.toLowerCase(),k=t===q?0:t.startsWith(q)?1:cnt(t,q)?2:cnt((x.d||'').toLowerCase(),q)?3:x.d!=='สารบัญ'&&ws.length>1&&ws.every(w=>cnt(t+' '+(x.d||'').toLowerCase(),w))?3.2:9;if(k<9)s.push([k+(x.k==='s'?(x.m?.2:0):x.k==='h'?.3:.5),x]);}for(const x of secs()){const h=x.t.toLowerCase()+' '+x.x;let n=cnt(x.x,q);if(!n&&ws.length>1)n=Math.min(90,...ws.map(w=>cnt(h,w)))/100;if(n&&!s.some(a=>a[1].i===x.i))s.push([5-Math.min(n,90)/100,x]);}return s.sort((a,b)=>a[0]-b[0]).slice(0,12).map(a=>a[1]);}
$$('.cf').forEach(cf=>{const inp=$('input',cf),ul=$('.cf-l',cf);let sel=0,res=[];
  const shut=()=>{ul.hidden=true;inp.setAttribute('aria-expanded',false);inp.removeAttribute('aria-activedescendant');};
  const draw=()=>{const q=inp.value;res=find(q);sel=0;if(!norm(q)){shut();return;}$('.vh',cf).textContent=res.length?'พบ '+res.length+' รายการ':'ไม่พบคำนี้ในเล่ม';
    ul.replaceChildren(...(res.length?res.map((x,i)=>{const li=document.createElement('li');li.id=ul.id+i;li.setAttribute('role','option');li.setAttribute('aria-selected',i===0);const b=document.createElement('b');b.textContent=x.t;const sp=document.createElement('span');sp.textContent=x.k==='s'?x.d:'';const sm=document.createElement('small');sm.textContent=x.k==='s'?'เปิดหน้าจอจำลอง':x.k==='h'?'หัวข้อใน '+x.d:x.d;li.append(b,sp,sm);li.onmousedown=e=>{e.preventDefault();sel=i;go();};return li;}):[Object.assign(document.createElement('li'),{className:'none',textContent:'ไม่พบคำนี้ในเล่ม ลองพิมพ์ T-code หรือคำที่สั้นลง เช่น TECO'})]));
    ul.hidden=false;inp.setAttribute('aria-expanded',true);mark();};
  const mark=()=>{[...ul.children].forEach((l,i)=>l.setAttribute('aria-selected',i===sel));const l=ul.children[sel];if(l&&res.length){l.scrollIntoView({block:'nearest'});inp.setAttribute('aria-activedescendant',l.id);}};
  const go=()=>{const x=res[sel];if(!x)return;shut();inp.blur();if(x.k==='s'){back=inp;open(x.i,x.v,x.t);return;}side(false);if(location.hash==='#'+x.i)document.getElementById(x.i).scrollIntoView();else location.hash=x.i;};
  inp.onclick=()=>{if(ul.hidden)draw();};inp.oninput=draw;inp.onfocus=()=>{if(inp.value&&!quiet)draw();};inp.onblur=()=>setTimeout(shut,120);
  inp.onkeydown=e=>{if(ul.hidden&&/^Arrow(Down|Up)$/.test(e.key)){draw();e.preventDefault();return;}if(e.key==='ArrowDown'){sel=Math.min(sel+1,res.length-1);mark();e.preventDefault();}else if(e.key==='ArrowUp'){sel=Math.max(sel-1,0);mark();e.preventDefault();}else if(e.key==='Escape')shut();};
  cf.onsubmit=e=>{e.preventDefault();if(!res.length)draw();go();};});
// the side column's command field steps in once the large one has scrolled away
if('IntersectionObserver'in window)new IntersectionObserver(a=>$('.side').classList.toggle('top',a[a.length-1].isIntersecting)).observe($('.hero .cf'));
// side column: current section and how far the reader has come
const box=$('.side');function side(o){box.classList.toggle('open',o);$('.navb').setAttribute('aria-expanded',o);}
$('.navb').onclick=()=>side(!box.classList.contains('open'));
document.addEventListener('pointerdown',e=>{if(!e.target.closest('.side'))side(false);});box.addEventListener('keydown',e=>{if(e.key==='Escape'&&box.classList.contains('open')){side(false);$('.navb').focus();}});
const chs=$$('.ch'),lis=chs.map(c=>$(`#nav>li[data-c="${c.id}"]`)),heads=$$('.ch h3');let tick=0,cur=null;
function spy(){tick=0;const y=innerHeight*.28;let k=0;chs.forEach((c,i)=>{if(c.getBoundingClientRect().top<=y)k=i;});const r=chs[k].getBoundingClientRect(),p=Math.max(0,Math.min(1,(y-r.top)/r.height));
  lis.forEach((l,i)=>{l.classList.toggle('past',i<k);l.classList.toggle('on',i===k);});lis[k].style.setProperty('--p',(p*100).toFixed(1)+'%');
  let h=null;for(const x of heads){if(x.getBoundingClientRect().top<=y)h=x;else break;}
  const id=h&&h.id;if(id!==cur){cur=id;$$('#nav [aria-current]').forEach(a=>a.removeAttribute('aria-current'));const a=id&&$(`#nav a[href="#${id}"]`);if(a){a.setAttribute('aria-current','true');const n=$('#nav');if(n.scrollHeight>n.clientHeight){const d=a.getBoundingClientRect(),m=n.getBoundingClientRect();if(d.top<m.top+40||d.bottom>m.bottom-40)n.scrollTop+=d.top-m.top-m.height/2;}}}}
// a diagram wider than its place can be moved with the arrow keys
const wide=()=>$$('.dg-s').forEach(e=>{const o=e.scrollWidth>e.clientWidth+1;for(const [k,v] of [['tabindex',0],['role','group'],['aria-label','Flow Diagram เลื่อนไปด้านข้างได้']])o?e.setAttribute(k,v):e.removeAttribute(k);});addEventListener('resize',wide);wide();
addEventListener('scroll',()=>{if(!tick)tick=requestAnimationFrame(spy);},{passive:true});addEventListener('resize',spy);spy();
})();
