// Draws a flow diagram from content/diagrams/<name>.jsx as inline SVG that follows the page's colours and fonts.
const fs=require('fs'),path=require('path'),esbuild=require('esbuild'),React=require('react'),{renderToStaticMarkup}=require('react-dom/server');
function svg(name){
  const src=fs.readFileSync(path.join(__dirname,'../content/diagrams',name+'.jsx'),'utf8');
  const js=esbuild.transformSync(src,{loader:'jsx',jsx:'automatic',format:'cjs',sourcefile:name+'.jsx'}).code,m={exports:{}};
  new Function('module','exports','require',js)(m,m.exports,require);
  let s=renderToStaticMarkup(React.createElement(m.exports.default));
  // the same id may stand in several diagrams: make it unique
  for(const [,i] of [...s.matchAll(/ id="([^"]+)"/g)]) s=s.split(`id="${i}"`).join(`id="d-${name}-${i}"`).split(`url(#${i})`).join(`url(#d-${name}-${i})`);
  return {name,svg:s};
}
module.exports={svg};
