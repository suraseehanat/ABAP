// Checks the built page: is all the text there, do search, windows, keyboard and phone view work, is everything readable?
//   node check.js [file.html]        (needs Playwright with Chromium, see README.md)
const fs=require('fs'),path=require('path'),{pathToFileURL}=require('url'),{spawnSync}=require('child_process'),cheerio=require('cheerio'),{read}=require('./source'),chromium=require('./browser');
const FILE=path.resolve(process.argv[2]||path.join(__dirname,'../Plant-Maintenance-with-SAP-User-Guide.html')),PAGE=pathToFileURL(FILE).href;
let failed=0; const ok=(name,good,info='')=>{if(!good) failed++; console.log(good?'ok  ':'FAIL',name,good?'':info);};
const list=(name,bad)=>ok(name,!bad.length,`(${bad.length}) `+bad.slice(0,5).join(' | '));

// ---- every paragraph, list item, table cell and caption of the text source stands in the page, in the same order
function text(){
  const norm=s=>s.replace(/\s+/g,' ').trim(), blocks=($,root)=>root.find('p,li,td,th,h2,h3,h4,figcaption').get().map(e=>{const c=$(e).clone();c.find('ul,ol,table,figure').remove();return norm(c.text());}).filter(Boolean);
  const a=cheerio.load('<div id="R">'+read()+'</div>',null,false),b=cheerio.load(fs.readFileSync(FILE,'utf8'));
  const [lead,...want]=blocks(a,a('#R')); ok('opening sentence stands on the first screen',norm(b('.hero-tx>p').first().text())===lead);
  // the page adds chapter bands, screens and the section on reading them (c0-5 to the end of the overview)
  const main=b('main'); main.find('#c0-5').nextAll().addBack().remove(); main.find('.scr,.band,.scl,.vh').remove(); const have=blocks(b,main);
  const missing=[]; let j=0; for(const t of want){const k=have.indexOf(t,j); if(k<0) missing.push(t.slice(0,60)); else j=k+1;}
  list('all text of the guide is in the page',missing); if(!missing.length) ok('no text appears twice',have.length===want.length,`${have.length} pieces, ${want.length} in the source`);
  ok('all diagrams and tables are there',a('figure[data-diagram]').length===b('.dg svg').length&&a('table').length===main.find('.tw table').length);
}

(async()=>{
if(!process.argv[2]) ok('the page was built from the present sources',!spawnSync(process.execPath,[path.join(__dirname,'build.js'),'--same']).status,'- run "npm run build" or "npm run words" first, then check again');
text();
const browser=await chromium.launch(); const errors=[];
const open=async(o={},js=true)=>{const c=await browser.newContext({viewport:{width:1440,height:900},reducedMotion:'reduce',javaScriptEnabled:js,...o}),p=await c.newPage();p.setDefaultTimeout(5000);
  p.on('pageerror',e=>errors.push(e.message));p.on('console',m=>{if(m.type()==='error')errors.push(m.text());});p.on('request',r=>{if(!/^(data|blob):/.test(r.url())&&!(r.isNavigationRequest()&&/^file:/.test(r.url())))errors.push('loads '+r.url());});
  await p.goto(PAGE);if(js)await p.evaluate(()=>document.fonts.ready);return p;};
const p=await open(); const isOpen=()=>p.$eval('#peek',d=>d.open);

// ---- links and search entries
const [dead,twice,lost]=await p.evaluate(()=>{const has=i=>!!document.getElementById(i),ids=[...document.querySelectorAll('[id]')].map(e=>e.id);
  return [[...document.querySelectorAll('a[href^="#"]')].filter(a=>a.id!=='peek-a'&&!has(decodeURIComponent(a.hash.slice(1)))).map(a=>a.hash+' '+a.textContent),ids.filter((x,i)=>ids.indexOf(x)<i),
    JSON.parse(document.getElementById('ix').textContent).filter(x=>!has(x.k==='s'?'scr-'+x.i:x.i)||x.k==='s'&&x.v&&document.querySelectorAll(`#scr-${x.i} .vw`).length<=x.v).map(x=>x.t)];});
list('links inside the page lead somewhere',dead); list('every id is used once',twice); list('every search entry leads somewhere',lost);
list('every T-code link and every tab opens a view that is drawn',await p.evaluate(()=>[...document.querySelectorAll('a[data-scr],.scr [data-go]')].filter(a=>{const s=a.dataset.scr?document.getElementById('scr-'+a.dataset.scr):a.closest('.scr');return !s||s.querySelectorAll('.vw').length<=+(a.dataset.v||a.dataset.go||0);}).map(a=>a.textContent)));

// ---- search and the window with a screen
await p.fill('#q1','iw32'); ok('search finds a T-code',/^IW32/.test(await p.innerText('#q1-l li')));
await p.press('#q1','Enter'); ok('Enter opens the screen',await isOpen());
for(let k=0;k<12;k++) await p.keyboard.press('Tab'); ok('Tab stays in the window',await p.evaluate(()=>document.activeElement===document.body||!!document.activeElement.closest('#peek')));
await p.keyboard.press('Escape'); ok('Escape closes the window',!await isOpen());
await p.fill('#q1','TECO'); ok('search finds a word',await p.locator('#q1-l li:not(.none)').count()>0); await p.fill('#q1','xxxx'); ok('search says when it finds nothing',await p.locator('#q1-l li.none').count()===1); await p.fill('#q1','');
const chip=p.locator('main p a.tc[data-scr]').first(); await chip.scrollIntoViewIfNeeded(); const y=await p.evaluate(()=>scrollY); await chip.click(); ok('a T-code in the text opens its screen',await isOpen());
await p.mouse.click(5,5); ok('a click outside closes it',!await isOpen()); ok('the page stays where it was',Math.abs(await p.evaluate(()=>scrollY)-y)<3);
await p.evaluate(()=>scrollTo(0,0)); await p.fill('#q1','MIGO'); await p.press('#q1','Enter'); await p.click('#peek-a'); await p.waitForTimeout(500);
ok('"read in chapter" goes to the screen in the text',!await isOpen()&&await p.$eval('#scr-migo',e=>Math.abs(e.getBoundingClientRect().top)<200));

// ---- views of a screen, numbers and explanations, table of contents
const view=k=>p.$eval('#scr-iw32',(s,k)=>[...s.querySelectorAll('.vw')].every((v,i)=>v.hidden===(i!==k)),k);
await p.focus('#scr-iw32 .seg button'); await p.keyboard.press('ArrowRight'); ok('arrow key changes the view',await view(1));
await p.click('#scr-iw32 .vw:not([hidden]) .tab.go'); ok('a tab in the drawing changes the view',await view(0));
await p.hover('#scr-iw32 .vw:not([hidden]) .nt li:nth-child(2)'); ok('an explanation lights up its number',await p.locator('#scr-iw32 .vw:not([hidden]) .lit').count()===2);
await p.click('#nav a[href="#c3"]'); await p.waitForTimeout(500); ok('table of contents goes to the chapter and marks it',await p.$eval('#c3',e=>Math.abs(e.getBoundingClientRect().top)<60)&&await p.$eval('#nav li[data-c=c3]',e=>e.classList.contains('on')));

// ---- flow diagrams: text inside its box and not on top of other text
list('text in the flow diagrams fits',await p.evaluate(()=>[...document.querySelectorAll('.dg')].flatMap(f=>{const s=f.querySelector('svg'),vb=s.viewBox.baseVal,out=[];
  const T=[...s.querySelectorAll('text')].map(t=>({b:t.getBBox(),s:t.textContent.trim()})).filter(x=>x.s),R=[...s.querySelectorAll('rect')].map(r=>r.getBBox()).filter(q=>q.width>30&&q.height>16);
  T.forEach(({b,s:t},i)=>{if(b.x<vb.x-.5||b.x+b.width>vb.x+vb.width+.5||b.y<vb.y-1||b.y+b.height>vb.y+vb.height+1)out.push(`${f.id}: outside the picture: ${t}`);
    const cx=b.x+b.width/2,cy=b.y+b.height/2,q=R.filter(q=>cx>q.x&&cx<q.x+q.width&&cy>q.y&&cy<q.y+q.height).sort((m,n)=>m.width*m.height-n.width*n.height)[0];
    if(q&&Math.min(b.x-q.x,q.x+q.width-b.x-b.width)<3)out.push(`${f.id}: too wide for its box: ${t}`);
    for(const {b:c,s:u} of T.slice(i+1))if(Math.min(b.x+b.width,c.x+c.width)-Math.max(b.x,c.x)>1&&Math.min(b.y+b.height,c.y+c.height)-Math.max(b.y,c.y)>Math.min(b.height,c.height)*.45)out.push(`${f.id}: on top of each other: ${t} / ${u}`);});
  return out;})));

// ---- contrast (WCAG AA) and size of the letters, light and dark
for(const colorScheme of ['light','dark']){const q=await open({colorScheme}); const [low,small]=await q.evaluate(()=>{
  const cx=Object.assign(document.createElement('canvas'),{width:1,height:1}).getContext('2d',{willReadFrequently:true}),memo={};
  const rgb=c=>{if(memo[c])return memo[c];cx.clearRect(0,0,1,1);cx.fillStyle=c;cx.fillRect(0,0,1,1);const d=cx.getImageData(0,0,1,1).data;return memo[c]=[d[0],d[1],d[2],d[3]/255];};
  const lum=c=>{const [r,g,b]=c.map(v=>(v/=255)<=.03928?v/12.92:((v+.055)/1.055)**2.4);return .2126*r+.7152*g+.0722*b;},over=(a,b)=>[0,1,2].map(i=>a[i]*a[3]+b[i]*(1-a[3])).concat(1);
  const ground=e=>{const st=[];for(let q=e;q;q=q.parentElement){const s=getComputedStyle(q),m=/gradient/.test(s.backgroundImage)&&s.backgroundImage.match(/rgba?\([^)]+\)|#[0-9a-f]+|color\([^)]+\)/gi);if(m){st.push(rgb(m[m.length-1]));break;}const c=rgb(s.backgroundColor);if(c[3])st.push(c);if(c[3]===1)break;}return st.reduceRight((o,c)=>over(c,o),[255,255,255,1]);};
  const low=new Map(),small=new Map(),tw=document.createTreeWalker(document.body,NodeFilter.SHOW_TEXT);let n;document.querySelectorAll('.vw[hidden]').forEach(v=>v.hidden=false);
  while(n=tw.nextNode()){const e=n.parentElement,t=n.data.replace(/\u200b/g,'').trim();if(!t||e.closest('script,style,svg,dialog,.vh,.skip,.dim>.gbi')||!e.getClientRects().length)continue;
    const s=getComputedStyle(e),px=parseFloat(s.fontSize),g=ground(e),a=lum(over(rgb(s.color),g)),b=lum(g),r=(Math.max(a,b)+.05)/(Math.min(a,b)+.05);
    if(r<(px>=24||px>=18.66&&+s.fontWeight>=700?3:4.5))low.set(s.color+g,`${r.toFixed(2)} "${t.slice(0,30)}"`);if(px<13&&!e.closest('.gui'))small.set(e.className||e.tagName,`${px}px "${t.slice(0,30)}"`);}
  return [[...low.values()],[...small.values()]];});
  list(`letters stand out from the background (${colorScheme})`,low); if(colorScheme==='light'){list('no letters under 13px outside the drawings',small);
    await q.setViewportSize({width:810,height:900}); // the drawn windows are never narrower than here
    list('values in the drawn screens fit their fields',await q.evaluate(()=>[...document.querySelectorAll('main .gui .i')].filter(e=>e.scrollWidth>e.clientWidth+1).map(e=>`${e.closest('.scr').id}: ${e.textContent}`)));
    list('text in the tables of the drawn screens fits its cell',await q.evaluate(()=>{const r=document.createRange(),out=[];for(const c of document.querySelectorAll('main .gui .tb :is(td,th)'))for(const t of c.childNodes)if(t.nodeType===3&&t.data.trim()){r.selectNode(t);if(r.getBoundingClientRect().right>c.getBoundingClientRect().right+1)out.push(`${c.closest('.scr').id}: ${t.data}`);}return out;}));} await q.context().close();}

// ---- no width makes the whole page scroll sideways
const wide=[]; for(const w of [320,360,390,480,600,700,768,834,900,1024,1240,1366,1920]){await p.setViewportSize({width:w,height:900});await p.waitForTimeout(60);const x=await p.evaluate(()=>document.documentElement.scrollWidth-document.documentElement.clientWidth);if(x>0)wide.push(`${w}px: ${x}px too wide`);} list('the page fits every window width',wide);

// ---- phone: contents button, and a tap on an explanation brings its number into view
const m=await open({viewport:{width:390,height:844},hasTouch:true,isMobile:true});
await m.evaluate(()=>scrollTo(0,2500)); await m.waitForTimeout(200); await m.tap('.navb'); ok('phone: contents open',await m.$eval('.pipe',e=>e.offsetHeight>100)); await m.tap('#nav a[href="#c2"]'); await m.waitForTimeout(500); ok('phone: contents close and go to the chapter',await m.$eval('.pipe',e=>!e.offsetHeight)&&await m.$eval('#c2',e=>Math.abs(e.getBoundingClientRect().top)<140));
list('phone: a tap on an explanation shows its number',await m.evaluate(()=>[...document.querySelectorAll('main .scr')].flatMap(s=>[...s.querySelectorAll('.vw')].flatMap((v,k)=>{const b=s.querySelectorAll('.seg button')[k];if(b)b.click();const g=v.querySelector('.gw');
  return [...v.querySelectorAll('.nt li')].filter(li=>{li.click();const h=g.querySelector(`[data-n="${li.dataset.n}"]`),a=(h.querySelector('.n')||h).getBoundingClientRect(),c=g.getBoundingClientRect();return !a.width||a.left<c.left-1||a.right>c.right+1;}).map(li=>`${s.id} view ${k+1} number ${li.dataset.n}`);}))));

// ---- without JavaScript everything is on the page
const n=await open({},false); ok('without JavaScript all views show, and no search field',await n.locator('.vw:visible').count()===await n.locator('.vw').count()&&await n.locator('.cf:visible').count()===0);
list('no errors, nothing loaded from outside',errors); await browser.close();
console.log(failed?`${failed} checks failed`:'all checks passed'); process.exitCode=failed?1:0;
})().catch(e=>{console.log('FAIL the check could not go on:',e.message.split('\n')[0]);process.exit(1);});
