// Hero picture: the cooling-water pump the whole guide follows, drawn as a side elevation.
const P={pipe:'#4fae93',pipeL:'#8bd8c0',pipeD:'#2f8a71',body:'#e2ece8',bodyL:'#ffffff',bodyD:'#b4c9c1',bodyDD:'#8fa9a0',mot:'#a9c9be',motL:'#cfe4dc',motD:'#7ea699',motDD:'#5f8a7d',or:'#f0641e',orL:'#ff9a5e',orD:'#c04a0e',con:'#0a4a3c',conL:'#1a6b58',conD:'#07382d',ln:'#ffffff'};
const fins=()=>{let s='';for(let y=238;y<=362;y+=12.4)s+=`<rect x="520" y="${y.toFixed(1)}" width="160" height="4.6" rx="2.3" fill="${P.motD}"/><rect x="520" y="${(y).toFixed(1)}" width="160" height="1.6" rx=".8" fill="${P.motL}"/>`;return s;};
const slots=(x,y,n,g,h)=>Array.from({length:n},(_,i)=>`<rect x="${x+i*g}" y="${y}" width="4" height="${h}" rx="2" fill="${P.orD}"/>`).join('');
const bolts=(pts)=>pts.map(([x,y])=>`<circle cx="${x}" cy="${y}" r="3.2" fill="${P.bodyDD}"/>`).join('');
const svg=`<svg viewBox="0 0 820 560" aria-hidden="true" focusable="false">
<defs>
<linearGradient id="h-v" x1="0" x2="1" y1="0" y2="0"><stop offset="0" stop-color="${P.pipe}"/><stop offset=".22" stop-color="${P.pipeL}"/><stop offset=".45" stop-color="${P.pipe}"/><stop offset="1" stop-color="${P.pipeD}"/></linearGradient>
<linearGradient id="h-h" x1="0" x2="0" y1="0" y2="1"><stop offset="0" stop-color="${P.pipe}"/><stop offset=".22" stop-color="${P.pipeL}"/><stop offset=".45" stop-color="${P.pipe}"/><stop offset="1" stop-color="${P.pipeD}"/></linearGradient>
<linearGradient id="h-b" x1="0" x2="0" y1="0" y2="1"><stop offset="0" stop-color="${P.body}"/><stop offset=".25" stop-color="${P.bodyL}"/><stop offset=".6" stop-color="${P.body}"/><stop offset="1" stop-color="${P.bodyD}"/></linearGradient>
<linearGradient id="h-m" x1="0" x2="0" y1="0" y2="1"><stop offset="0" stop-color="${P.mot}"/><stop offset=".22" stop-color="${P.motL}"/><stop offset=".6" stop-color="${P.mot}"/><stop offset="1" stop-color="${P.motD}"/></linearGradient>
<linearGradient id="h-o" x1="0" x2="0" y1="0" y2="1"><stop offset="0" stop-color="${P.or}"/><stop offset=".2" stop-color="${P.orL}"/><stop offset=".5" stop-color="${P.or}"/><stop offset="1" stop-color="${P.orD}"/></linearGradient>
</defs>
<rect x="-3000" y="500" width="7000" height="600" fill="#073c30"/><rect x="-3000" y="500" width="7000" height="3" fill="#0d6d58"/>
<ellipse cx="415" cy="517" rx="378" ry="12" fill="#042a21"/>
<path d="M92 452h650l22 60H70z" fill="${P.con}"/><path d="M92 452h650l4 11H88z" fill="${P.conL}"/>
<rect x="112" y="434" width="612" height="18" rx="3" fill="${P.bodyD}"/><rect x="112" y="434" width="612" height="6" rx="3" fill="${P.body}"/>
<g><!-- suction pipe -->
<ellipse cx="23" cy="516" rx="44" ry="8" fill="#042a21"/>
<path d="M106 272H44a50 50 0 0 0-50 50v194h58V338a8 8 0 0 1 8-8h46z" fill="${P.pipe}"/>
<path d="M106 278H46a46 46 0 0 0-46 46v192" fill="none" stroke="${P.pipeL}" stroke-width="9" opacity=".8"/><path d="M106 324H60a14 14 0 0 0-14 14v178" fill="none" stroke="${P.pipeD}" stroke-width="12"/>
<rect x="-18" y="506" width="82" height="11" rx="3" fill="${P.bodyD}"/><rect x="-18" y="506" width="82" height="4" rx="2" fill="${P.body}"/>
<rect x="106" y="272" width="46" height="58" fill="url(#h-h)"/>
<path d="M13 470v-36H4l19-24 19 24h-9v36z" fill="#fff" opacity=".92"/>
<rect x="100" y="262" width="13" height="78" rx="3" fill="url(#h-b)"/><rect x="113" y="262" width="13" height="78" rx="3" fill="${P.bodyD}"/>
<rect x="-14" y="372" width="74" height="12" rx="3" fill="url(#h-v)" style="fill:${P.bodyD}"/><rect x="-14" y="372" width="74" height="4" rx="2" fill="${P.body}"/>
</g>
<g><!-- discharge pipe -->
<rect x="226" y="-420" width="58" height="590" fill="url(#h-v)"/>
<path d="M244 128V92h-9l20-24 20 24h-9v36z" fill="#fff" opacity=".92"/>
<rect x="214" y="150" width="82" height="13" rx="3" fill="${P.bodyD}"/><rect x="214" y="163" width="82" height="13" rx="3" fill="url(#h-b)"/>
</g>
<g><!-- pump casing -->
<path d="M218 372h74l16 62H202z" fill="${P.bodyD}"/><path d="M218 372h74l3 12h-80z" fill="${P.bodyDD}" opacity=".55"/>
<path d="M232 176h46l10 62h-66z" fill="url(#h-v)" style="fill:${P.body}"/><path d="M262 176h16l10 62h-20z" fill="${P.bodyD}"/>
<rect x="150" y="256" width="14" height="90" rx="3" fill="${P.bodyD}"/><path d="M164 270h42v62h-42z" fill="url(#h-b)"/>
<rect x="198" y="226" width="106" height="150" rx="30" fill="url(#h-b)"/>
<path d="M228 226h46c17 0 30 13 30 30v90c0 17-13 30-30 30h-10c17 0 28-13 28-30v-90c0-17-11-30-28-30z" fill="${P.bodyD}" opacity=".7"/>
<rect x="300" y="240" width="12" height="122" rx="4" fill="${P.bodyDD}"/>${bolts([[306,252],[306,276],[306,326],[306,350]])}
</g>
<g><!-- seal chamber, shaft, bearing housing -->
<rect x="312" y="293" width="196" height="16" fill="${P.bodyDD}"/><rect x="312" y="295" width="196" height="4" fill="${P.bodyL}"/>
<path d="M312 262h20l14 14v50l-14 14h-20z" fill="url(#h-b)"/>
<path d="M322 282h18v38h-18z" fill="${P.con}"/><path d="M325 286h12v30h-12z" fill="${P.or}"/>
<path d="M346 268h64c6 0 10 4 10 10v46c0 6-4 10-10 10h-64z" fill="url(#h-b)"/>
<rect x="356" y="262" width="7" height="78" rx="3" fill="${P.bodyDD}"/><rect x="404" y="262" width="7" height="78" rx="3" fill="${P.bodyDD}"/>
<path d="M368 340h28l10 94h-48z" fill="${P.bodyD}"/>
<rect x="380" y="246" width="7" height="18" fill="${P.bodyDD}"/><circle cx="383.500" cy="231" r="17" fill="${P.body}"/><circle cx="383.500" cy="231" r="12.500" fill="#fff"/><path d="M383.500 231l7-7.500" stroke="${P.orD}" stroke-width="2.400" stroke-linecap="round"/><path d="M375 236a9.500 9.500 0 1 1 17 0" fill="none" stroke="${P.bodyDD}" stroke-width="1.600"/>
</g>
<g><!-- coupling guard -->
<path d="M430 434v-128c0-26 14-44 36-44s36 18 36 44v128h-12v-86h-48v86z" fill="${P.orD}"/>
<rect x="426" y="256" width="80" height="92" rx="14" fill="url(#h-o)"/>${slots(440,284,5,12.5,42)}
</g>
<g><!-- motor -->
<path d="M534 376h42l8 58h-58z" fill="${P.motDD}"/><path d="M632 376h42l8 58h-58z" fill="${P.motDD}"/>
<rect x="556" y="192" width="82" height="40" rx="6" fill="${P.motD}"/><rect x="556" y="192" width="82" height="14" rx="6" fill="${P.motL}"/>
<rect x="506" y="224" width="188" height="154" rx="16" fill="url(#h-m)"/>${fins()}
<rect x="500" y="232" width="18" height="138" rx="7" fill="${P.motD}"/><rect x="500" y="240" width="6" height="122" rx="3" fill="${P.motL}"/>
<path d="M684 230h22c15 0 26 12 26 27v88c0 15-11 27-26 27h-22z" fill="${P.motD}"/>
${[256,272,288,304,320,336].map(y=>`<rect x="700" y="${y}" width="24" height="6" rx="3" fill="${P.motDD}"/>`).join('')}
<rect x="566" y="278" width="78" height="46" rx="4" fill="${P.bodyL}"/><path d="M574 290h40M574 300h62M574 310h52" stroke="${P.motDD}" stroke-width="3" stroke-linecap="round"/>
</g>
<g class="dots" font-family="Arial,sans-serif" font-weight="700" font-size="27" text-anchor="middle">${[[228,216,1],[331,300,2],[383,231,3],[690,214,4],[150,482,5]].map(([x,y,n])=>`<circle cx="${x}" cy="${y}" r="23" fill="#fff" stroke="#0b5d4b" stroke-width="3"/><text x="${x}" y="${y+9.5}" fill="#0b5d4b">${n}</text>`).join('')}</g>
<g fill="none" stroke="#fff" stroke-width="1.400" opacity=".85" class="lead">
<path d="M150 118v92l62 42"/><path d="M331 300V110"/><path d="M400 222L470 170"/><path d="M640 250L662 86"/>
</g>
</svg>`;
// marker position (x,y in % of the picture) and the side its label sits on
const TAGS=[
{lx:18.3,ly:20.4,n:1,c:'r',t:'ปั๊มน้ำหล่อเย็น',s:'Equipment 10000451'},
{lx:40.4,ly:19,n:2,t:'ซีล, Bearing, ปะเก็น',s:'BOM ของเครื่อง'},
{lx:57.4,ly:29.7,n:3,t:'อุณหภูมิ Bearing',s:'Measuring Point'},
{lx:77.5,ly:14,n:4,t:'มอเตอร์',s:'Equipment 10000452'},
{lx:50.5,ly:87,n:5,c:'in',t:'ตำแหน่งปั๊มที่ 1',s:'Functional Location 1000-CW-P01'}];
module.exports={svg,TAGS};
