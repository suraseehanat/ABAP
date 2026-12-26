// Turns content/guide-text.html into the chapters of the page: ids, links between chapters, T-code links, table styles, search entries.
const fs=require('fs'),path=require('path'),cheerio=require('cheerio');
const {svg}=require('./diagrams');
const esc=s=>s.replace(/&/g,'&amp;').replace(/</g,'&lt;').replace(/>/g,'&gt;');
// the text is edited by hand, and one forgotten closing tag would change everything after it: name the line
function closed(src){
  const open=[],line=i=>'content/guide-text.html line '+src.slice(0,i).split('\n').length;
  for(const m of src.matchAll(/<!--[^]*?-->|<(\/?)([a-z][a-z0-9]*)\b(?:"[^"]*"|[^">])*>/gi)){
    const t=(m[2]||'').toLowerCase(); if(!t||/^(br|hr|img|wbr|col)$/.test(t)) continue;
    if(!m[1]){open.push([t,m.index]);continue;}
    const [o,i]=open.pop()||[]; if(o!==t) throw new Error(o?`${line(i)}: <${o}> is not closed before </${t}>`:`${line(m.index)}: </${t}> without <${t}>`);
  }
  if(open.length) throw new Error(`${line(open[0][1])}: <${open[0][0]}> is not closed`);
  return src;
}
// every <h1 id> starts a chapter; line breaks between tags and comments are layout only
function load(){
  const $=cheerio.load(closed(fs.readFileSync(path.join(__dirname,'../content/guide-text.html'),'utf8')).replace(/>\s*\n\s*</g,'><'),null,false);
  const chapters=[];
  $.root().contents().each((_,n)=>{
    if(n.type==='comment') return;
    if(n.type==='text'){ if(n.data.trim()) throw new Error('text outside a paragraph: '+n.data.trim().slice(0,60)); return; }
    if(n.name==='h1'){ if(!$(n).attr('id')) throw new Error(`content/guide-text.html: the chapter "${$(n).text()}" needs an id, such as <h1 id="c6">`); chapters.push({key:$(n).attr('id'),title:$(n).text(),nodes:[]}); }
    else chapters[chapters.length-1].nodes.push($.html(n));
  });
  return chapters;
}
const chapters=load();
// the chapter in which each screen stands
const placed=Object.fromEntries(chapters.flatMap(ch=>[...ch.nodes.join('').matchAll(/<figure data-screen="([^"]+)"/g)].map(m=>[m[1],ch.key])));
// T-codes named in the guide (whole words only); a new one must be added here to be marked in the text, and in SIS in content/screens/index.js to open a screen
const TC=['IW21','IW22','IW23','IW24','IW25','IW26','IW28','IW29','IW31','IW32','IW33','IW34','IW37N','IW38','IW39','IW3D','IW41','IW42','IW44','IW45','IW47','IW48','IW49N','IW81','IW8W',
'IE01','IE02','IE03','IE05','IE4N','IL01','IL02','IL03','IL05','IH01','IH03','IH06','IH08','IB01','IB02','IB03','IB11','IB12','IB13','IK01','IK02','IK03','IK07','IK08','IK11','IK12','IK13','IK17','IK18','IK34','IR01','IR02','IR03',
'IA01','IA02','IA03','IA05','IA06','IA07','IA08','IA09','IA11','IA12','IA13','IP02','IP03','IP04','IP05','IP06','IP10','IP11','IP12','IP15','IP16','IP17','IP18','IP19','IP24','IP30H','IP30','IP41','IP42','IP43',
'CS01','CS02','CS03','CR01','CR02','CR03','CM01','CM33','MIGO','ML81N','MIRO','ME21N','KO88','KO8GH','KO8G','COFC','MCI5','MCI8','MCJB','MCJC','SU3','SE11','SLG1','OIOB','IWR1','WPS1','ADSUBCON','QE51N','QA11','IPMD','IPM2'];
const RE_TC=new RegExp('(?<![A-Za-z0-9_/])('+TC.slice().sort((a,b)=>b.length-a.length).join('|')+')(?![A-Za-z0-9_])','g');
const SEG1="[A-Z][A-Za-z0-9./()]*(?: [A-Za-z0-9./()]+)*",SEG="[A-Z(][A-Za-z0-9./()]*(?: [A-Za-z0-9./()]+)*";
const RE_PATH=new RegExp(`${SEG1}(?: &gt; ${SEG})+(?: &gt;)?`,'g');
function decorate($,scope,screenFor){
  let sec='';
  // wrap T-codes in running text and tables; codes that have a drawn screen become links to it
  const walk=n=>{
    if(n.type==='text'){
      const t=n.data; if(!t.trim()) return;
      let h=esc(t); const box=$(n).closest('tr,li,p').text();
      h=h.replace(RE_PATH,m=>{let k=m,tail='';if(k.endsWith(' &gt;')){k=k.slice(0,-5);tail=' &gt;';}const o=(k.match(/\(/g)||[]).length,c=(k.match(/\)/g)||[]).length;if(c>o&&k.endsWith(')')){k=k.slice(0,-1);tail=')'+tail;}return `<span class="mp">${k.split(' &gt; ').join('<i> &gt; </i>')}</span>`+tail;});
      h=h.replace(RE_TC,c=>{const x=screenFor(c,sec,box);return x?`<a class="tc" href="#scr-${x.id}" data-scr="${x.id}"${x.v?` data-v="${x.v}"`:''}>${c}</a>`:`<span class="tc">${c}</span>`;});
      if(h!==esc(t)) $(n).replaceWith(h);
      return;
    }
    if(n.type!=='tag'||['a','svg','h1','h2','h3','figure','code','style'].includes(n.name)) return;
    for(const c of [...n.children]) walk(c);
  };
  scope.each((_,n)=>{for(const c of [...n.children]){if(c.type==='tag'&&/^h[2-4]$/.test(c.name))sec=$(c).attr('id')||sec;walk(c);}});
}
function build(screenFor,addScreens){
  const out=[]; const index=[];
  for(const ch of chapters){
    const $=cheerio.load('<div id="R">'+ch.nodes.join('')+'</div>',null,false); const R=$('#R');
    if(ch.key==='c0'){ ch.lead=R.children('p').first().text(); R.children('p').first().remove(); // the opening sentence stands on the first screen
      ch.asks={}; R.find('table').last().find('tbody tr').each((_,r)=>{const t=$(r).children('td');ch.asks[$(t[0]).text().trim()]=$(t[1]).text().trim();});
    }
    // links to another chapter stay in the page, all others open a new tab
    R.find('a').each((_,a)=>{if($(a).attr('href').startsWith('#')) $(a).attr('class','in'); else $(a).attr('target','_blank').attr('rel','noopener');});
    R.find('figure[data-diagram]').each((_,f)=>{const d=svg($(f).attr('data-diagram')),cap=$(f).find('figcaption').html()||''; $(f).replaceWith(`<figure class="dg" id="dg-${d.name}"><div class="dg-s">${d.svg}</div><figcaption>${cap}</figcaption></figure>`);});
    // headings have fixed ids in the text source, because screens, search and links refer to them; a new heading without one gets its id here
    let h2=ch.key,k=0; const toc=[];
    R.find('h2,h3').each((_,h)=>{ const id=$(h).attr('id')||`${h.name==='h2'?ch.key:h2}-n${++k}`; if(h.name==='h2') h2=id; $(h).attr('id',id); toc.push({id,l:h.name==='h2'?2:3,t:$(h).text()});});
    decorate($,R,screenFor);
    R.find('table').each((_,t)=>{
      const heads=$(t).find('thead th').map((_,x)=>$(x).text()).get(); const n=heads.length;
      let len=0,rows=0; $(t).find('tbody tr').each((_,r)=>{rows++; const k=$(r).children().length; if(k!==n) throw new Error(`content/guide-text.html: a table row has ${k} cells, but its table has ${n} columns: ${$(r).text().slice(0,60)}`);
        $(r).children('td').each((i,c)=>{len+=$(c).text().length; $(c).attr('data-l',heads[i]||'');});});
      const avg=len/Math.max(rows,1); const stack=n>=3&&avg>46;
      // a first column that repeats itself: on a phone the second cell heads the card
      const c0=$(t).find('tbody tr').map((_,r)=>$(r).children().first().text().trim()).get(); const k2=stack&&c0.some((x,k)=>k&&x===c0[k-1]);
      // short columns stay on one line as long as together they leave room for the long ones
      let used=0; for(let i=1;i<=n;i++){const col=$(t).find(`tr>:nth-child(${i})`),m=Math.max(...col.map((_,c)=>$(c).text().trim().length).get()); if(m<=24&&used+m<=46){used+=m; col.addClass('nw');}}
      $(t).find('td').each((_,c)=>{if(/^[A-Z][A-Z0-9]{3,5}( \/ [A-Z][A-Z0-9]{3,5}){1,2}$/.test($(c).text().trim())) $(c).addClass('nw');});
      if(stack) $(t).find('tbody td').each((_,c)=>{$(c).html(`<div>${$(c).html()}</div>`);});
      $(t).attr('class',`c${n}${stack?' stack':''}${k2?' k2':''}`); $(t).find('thead th').attr('scope','col').each((_,h)=>{if(!$(h).text().trim()) $(h).html('<span class="vh">เรื่องที่เทียบ</span>');});
      $(t).wrap('<div class="tw"></div>');
    });
    R.find('ol').attr('class','steps');
    // rows that the command field can jump to
    if(ch.key==='c5'){
      let sect='',sub='',k=0;
      R.children().each((_,n)=>{
        if(n.name==='h2'){sect=$(n).attr('id');sub='';return;} if(n.name==='h3'){sub=$(n).attr('id');return;}
        if(!$(n).hasClass('tw')) return;
        $(n).find('tbody tr').each((_,tr)=>{
          const td=$(tr).children('td'),c0=$(td[0]).text().trim(); const id='r'+(++k);
          if(sect==='c5-1'){const codes=new Set(); td.slice(1,sub==='c5-1-1'?3:2).each((_,d)=>{for(const m of $(d).text().matchAll(RE_TC)) codes.add(m[1]);}); if(codes.size){$(tr).attr('id',id);for(const c of codes) index.push({k:'t',t:c,d:c0,i:id});}}
          else if(sect==='c5-2'){const x=sub==='c5-2-4'?1:0;const code=$(td[x]).text().replace(/ *\(.*\)/,'').trim();$(tr).attr('id',id);index.push({k:'g',t:code,d:$(td[2]).text().trim(),i:id});}
          else if(sect==='c5-6'){$(tr).attr('id',id);index.push({k:'g',t:c0,d:$(td[1]).text().trim(),i:id});}
        });
      });
    }
    R.find('h3').each((_,h)=>{h.name=h.tagName='h4';}); R.find('h2').each((_,h)=>{h.name=h.tagName='h3';});
    addScreens(ch.key,$,R);
    out.push({key:ch.key,title:ch.title,toc,html:R.html(),lead:ch.lead,asks:ch.asks});
  }
  return {chapters:out,index};
}
module.exports={build,placed,esc};
