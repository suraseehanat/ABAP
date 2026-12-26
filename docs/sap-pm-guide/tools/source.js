// Reads content/guide-text.html, the text of the guide, for content.js and check.js. The text is written by hand,
// and one slip can change everything after it without a sign: such a slip stops here, with its line.
const fs=require('fs'),path=require('path'),cheerio=require('cheerio');
if(cheerio.load('<p>ก</p>',null,false).html()!=='<p>ก</p>') throw new Error('the wrong version of cheerio is installed: put package.json and package-lock.json from GitHub back, then run npm ci');
const FILE='content/guide-text.html',NOTE=/<!--[^]*?-->/g;
const span=c=>+c.attribs.colspan||1;

// every tag that opens closes again, in the right order; line(i) names the place of the letter i
function closed(src,line){
  const open=[];
  for(const m of src.matchAll(/<!--(?:[^]*?-->)?|<(\/?)([a-z][a-z0-9]*)\b(?:"[^"]*"|'[^']*'|[^"'>])*>/gi)){
    if(m[0]==='<!--') throw new Error(`${line(m.index)}: this comment has no -->`);
    const t=(m[2]||'').toLowerCase(),has=x=>open.some(o=>o[0]===x);
    if(!t||/^(br|hr|img|wbr|col)$/.test(t)||m[0].endsWith('/>')&&(t==='svg'||has('svg'))) continue;
    if(!m[1]){open.push([t,m.index]);continue;}
    if(!has(t)) throw new Error(`${line(m.index)}: </${t}> without <${t}>`);
    const [o,i]=open.pop(); if(o!==t) throw new Error(`${line(i)}: <${o}> is not closed before </${t}>`);
  }
  if(open.length){const [o,i]=open.pop(); throw new Error(`${line(i)}: <${o}> is not closed`);}
  return src;
}

let ids; const notes=[];
// a script refers to this heading; the section may be gone on purpose, so the build goes on and only says what is lost
function need(id,lost){if(!ids.has(id)) notes.push(`NOTE: ${FILE} has no heading with id="${id}" any more: ${lost}`);}

function read(){
  const raw=fs.readFileSync(path.join(__dirname,'..',FILE),'utf8'),line=i=>`${FILE} line ${raw.slice(0,i).split('\n').length}`;
  closed(raw,line);
  const $=cheerio.load(raw.replace(NOTE,c=>c.replace(/[^\n]/g,' ')),{sourceCodeLocationInfo:true},false); // blanks for comments, so that the lines stay
  const stop=(n,why)=>{while(!n.sourceCodeLocation) n=n.parent; throw new Error(`${FILE} line ${n.sourceCodeLocation.startLine}: ${why}`);}; // tags that the parser adds have no line
  let started=false;
  $.root().contents().each((_,n)=>{
    if(n.type==='text'){const i=n.data.search(/\S/); if(i>=0) throw new Error(`${line(n.sourceCodeLocation.startOffset+i)}: this text stands outside a paragraph: ${n.data.trim().slice(0,60)}`); return;}
    if(n.name!=='h1'){if(!started) stop(n,'this stands before the first chapter, <h1 id="c0">'); return;}
    if(!$(n).attr('id')) stop(n,'a chapter needs an id, such as <h1 id="c6">'); started=true;
  });
  $('a').each((_,a)=>{const to=$(a).attr('href')||''; if(!/^(#|https?:\/\/|mailto:)./.test(to)) stop(a,`the link "${$(a).text()}" needs href="#c2-4" for a heading or href="https://...", but has ${to||'nothing'}`);});
  $('figure').each((_,f)=>{const d=$(f).attr('data-diagram');
    if(d===undefined&&$(f).attr('data-screen')===undefined) stop(f,'a <figure> needs data-diagram="..." or data-screen="..."');
    if(d!==undefined&&!fs.existsSync(path.join(__dirname,`../content/diagrams/${d}.jsx`))) stop(f,`there is no diagram content/diagrams/${d}.jsx`);});
  const cells=r=>$(r).children().get().reduce((n,c)=>n+span(c),0);
  $('table').each((_,t)=>{
    const n=cells($(t).find('thead tr')); if(!n) stop(t,'a table needs the names of its columns in <thead><tr><th>...</th></tr></thead>');
    $(t).find('[rowspan]').each((_,c)=>stop(c,'rowspan cannot be used, because on a phone every row stands on its own'));
    $(t).find('tbody tr').each((_,r)=>{if(cells(r)!==n) stop(r,`this row has ${cells(r)} cells, but the table has ${n} columns`);});
  });
  ids=new Set($('h2,h3').get().map(h=>h.attribs.id));
  // line breaks between tags and comments are only there for the writer
  return raw.replace(NOTE,'').replace(/>\s*\n\s*</g,'><');
}
module.exports={read,closed,need,notes,span};
