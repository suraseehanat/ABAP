// Overview and chapter 1: finding one's way in SAP GUI, technical objects
const {i,r,t,cb,rb,btn,row,line,box,cols,area,grid,tabs,pane,tree,win,pop,menuPop}=require('../../tools/gui');
const E={pump:['10000451','ปั๊มน้ำหล่อเย็น'],mot:['10000452','มอเตอร์'],spare:['10000460','ปั๊มสำรอง']};
const L=(x,w)=>`<span class="l"${w?` style="flex-basis:${w}px"`:''}>${x}</span>`;
const list=[];

// ---------------------------------------------------------------- SAP Easy Access + parts of a screen
list.push({id:'easy',codes:[],name:'หน้าแรกของ SAP GUI และส่วนต่าง ๆ ของหน้าจอ',plain:'หน้าแรกของ SAP GUI',views:[
{t:'หน้าแรก (SAP Easy Access)',gui:win({title:'SAP Easy Access',cmd:'/nIW21',std:{cmd:1},menu:['Menu','Edit','Favorites','Extras','System','Help'],tc:'',
 app:[{i:'list'},{i:'fold'},'|',{i:'mat'},'|',{i:'star'},{i:'trash'},{i:'pen'},{i:'pgd'},{i:'pgu'}],
 body:tree([
  {d:0,o:1,i:'star',t:'Favorites',n:2},
  {d:1,t:'IW38 - Change PM Orders'},{d:1,t:'IW28 - Change Notifications'},
  {d:0,o:1,t:'SAP Menu',n:3},{d:1,o:0,t:'Office'},{d:1,o:0,t:'Cross-Application Components'},{d:1,o:1,t:'Logistics'},
  {d:2,o:1,t:'Plant Maintenance'},
  {d:3,o:0,t:'Preventive Maintenance'},{d:3,o:0,t:'Management of Technical Objects'},{d:3,o:1,t:'Maintenance Processing'},
  {d:4,o:1,t:'Notification'},{d:5,t:'IW21 - Create (General)',sel:1,n:4},{d:5,o:0,t:'Create (Special)'},{d:5,t:'IW22 - Change'},{d:5,t:'IW23 - Display'},{d:4,o:0,t:'Order'}])}),
 notes:['<b>ช่องคำสั่ง (Command field)</b> พิมพ์ T-code แล้วกด Enter ถ้าอยู่ในหน้าจออื่น ให้ใส่ /n นำหน้าเพื่อเปิดแทนหน้าเดิม หรือ /o เพื่อเปิดหน้าต่างใหม่','<b>Favorites</b> เก็บ T-code ที่ใช้ทุกวันไว้เปิดด้วยการดับเบิลคลิก','<b>SAP Menu</b> เมนูทั้งระบบ งานซ่อมบำรุงอยู่ใต้ Logistics','ดับเบิลคลิกชื่อเมนูได้ผลเท่ากับพิมพ์ T-code ถ้าไม่เห็นรหัสหน้าชื่อ ให้เปิดที่ Extras &gt; Settings &gt; Display technical names']},
{t:'หน้าจอทำงาน',gui:win({title:'Change PM Notification: Malfunction Report',cmd:'IW22',std:{save:2,back:3},menu:[{t:'Maintenance notification',n:1},'Edit','Goto','Extras','Environment','System','Help'],tc:'IW22',
 app:[{i:'flag',c:'g',t:'',n:4},{i:'flagc'},{i:'print'}],
 body:area([line(L('Notification'),r('10000321',{w:12,n:7}),r('M2',{w:3}),i('ซีลปั๊มรั่ว น้ำหยดที่เพลา',{w:38}))])+tabs(['Notification','Malfunction, breakdown','Location data','Scheduling overview','Items','Tasks','Activities'],'Notification',{},{n:{'Malfunction, breakdown':5}})+
  pane(box('Reference object',[row('Functional loc.',i('1000-CW-P01',{w:22,f4:1,n:6}),t('ตำแหน่งปั๊มที่ 1')),row('Equipment',i(E.pump[0],{w:22,f4:1}),t(E.pump[1]))]),box('Responsibilities',[row('Planner group',i('100',{w:4}),t('/'),i('1000',{w:5}),t('วางแผนงานเครื่องกล')),row('Reported by',i('OPER01',{w:12})),row('Notif.date',i('04.03.2027',{w:11}),i('08:20:00',{w:9}))])),
 msg:{t:'Notification 10000321 saved',n:8}}),
 notes:['<b>แถบเมนู</b> คำสั่งทั้งหมดของหน้าจอนี้ คู่มือเขียนเส้นทางแบบ Extras &gt; Settings แปลว่าเปิดเมนู Extras แล้วเลือก Settings','<b>Save</b> บันทึก (Ctrl+S) ถ้าออกโดยไม่บันทึก ข้อมูลที่แก้จะหาย','<b>Back, Exit, Cancel</b> ย้อนกลับหนึ่งหน้า ออกจากงานนี้ หรือยกเลิกหน้านี้','<b>แถบปุ่มของหน้าจอ</b> เปลี่ยนไปตาม T-code ถ้าอยากรู้ชื่อปุ่มในระบบจริง ให้วางเมาส์ค้างไว้','<b>แท็บ</b> แบ่งข้อมูลหนึ่งใบเป็นหลายหน้า จำนวนแท็บขึ้นกับที่บริษัทตั้งไว้','<b>ช่องสีขาว</b><span class="dk"> (ในโหมดมืดเป็นสีดำ)</span> กรอกได้ กด F4 เพื่อเลือกจากรายการ และกด F1 เพื่ออ่านความหมายของช่อง','<b>ช่องสีเทา</b><span class="dk"> (ในโหมดมืดเป็นสีเทาเข้ม)</span> ดูได้อย่างเดียว','<b>แถบสถานะ</b> ระบบตอบผลที่นี่ เขียวคือสำเร็จ เหลืองคือเตือน แดงคือผิดและต้องแก้ก่อน']}]});

// ---------------------------------------------------------------- IL01
const LT=['General','Location','Organization','Structure'];
const FM=['Functional location','Edit','Goto','Extras','Structure','Environment','System','Help'];
list.push({id:'il01',short:'สร้างตำแหน่ง',codes:['IL01'],name:'สร้างตำแหน่ง รหัสต้องตรงกับแบบที่ตั้งไว้',plain:'สร้าง Functional Location',views:[
{t:'หน้าแรก',gui:win({title:'Create Functional Location: Initial Screen',cmd:'IL01',menu:FM,tc:'IL01',minh:236,
 body:area([row('Functional loc.*',i('1000-CW-P01',{w:32,n:4,mono:1})),row('Edit mask',r('NNNN-AA-ANN',{w:32,n:2,mono:1})),row('HierLevels',r('   1  2   3',{w:32,n:3,mono:1})),'<div style="height:9px"></div>',row('StrIndicator*',i('PLANT',{w:7,f4:1,n:1}),t('โครงสร้างตามพื้นที่โรงงาน')),row('FunctLocCat.*',i('M',{w:3,dd:1}))],{lw:120})+box('Reference',[row('FunctLocation',i('',{w:40,n:5})),row('RefLocation',i('',{w:40}))],{lw:110})}),
 notes:['<b>StrIndicator</b> (Structure Indicator) ชุดกติกาของรหัสที่ทีมดูแลระบบตั้งไว้ ใส่แล้วกด Enter ระบบจะแสดงแบบของรหัส','<b>Edit mask</b> แบบของรหัส ตรงที่เป็น A ใส่ตัวอักษร ตรงที่เป็น N ใส่ตัวเลข','<b>HierLevels</b> บอกว่าแต่ละระดับจบที่ตัวไหน รหัสนี้มีสามระดับ คือ 1000, 1000-CW และ 1000-CW-P01','<b>Functional loc.</b> รหัสตำแหน่ง ตั้งแล้วเปลี่ยนไม่ได้ถ้าไม่ได้เปิด Alternative Labeling','<b>Reference</b> คัดลอกข้อมูลจากตำแหน่งที่มีอยู่แล้ว เช่นใช้ P01 เป็นแบบของ P02']},
{t:'แท็บ Structure',gui:win({title:'Create Functional Location: Master Data',cmd:'IL01',std:{save:4},menu:FM,tc:'IL01',app:[{i:'list',t:'Class overview'},{t:'Measuring points/counters'}],
 body:area([line(L('Functional loc.'),r('1000-CW-P01',{w:32,mono:1}),L('Cat.',26),r('M',{w:2})),row('Description',i('ตำแหน่งปั๊มที่ 1',{w:42})),row('Status',r('CRTE',{w:18}),btn('',{i:'info'}))])+tabs(LT,'Structure')+
  pane(box('Structuring',[row('StrIndicator',r('PLANT',{w:7}),t('โครงสร้างตามพื้นที่โรงงาน')),row('SupFunctLoc.',i('1000-CW',{w:32,n:1}),t('ระบบน้ำหล่อเย็น')),row('Position',i('',{w:5})),line(cb('EquipInstall.',1,{n:2}),cb('Single inst.',1,{n:3})),row('ConstType',i('',{w:18}))]))}),
 notes:['<b>SupFunctLoc.</b> ตำแหน่งแม่ ระบบหาให้จากรหัส ถ้าสร้างจากบนลงล่าง','<b>EquipInstall.</b> ติ๊กไว้คือติดตั้งเครื่องที่ตำแหน่งนี้ได้','<b>Single inst.</b> ติ๊กไว้คือติดตั้งได้ทีละตัว ต้องถอดตัวเก่าก่อนใส่ตัวใหม่','<b>Save</b> บันทึกแล้วจึงติดตั้งเครื่องที่ตำแหน่งนี้ได้']}]});

// ---------------------------------------------------------------- IH01
list.push({id:'ih01',short:'ดูโครงสร้าง',codes:['IH01'],cv:{IH01:1},name:'ดูโครงสร้างตำแหน่ง เครื่อง และชิ้นส่วนในหน้าเดียว',plain:'ดูโครงสร้างตำแหน่งและเครื่อง',views:[
{t:'หน้าเลือกข้อมูล',gui:win({title:'Functional Location Structure: Selection',cmd:'IH01',menu:['Program','Edit','Goto','System','Help'],tc:'IH01',app:[{i:'exec',n:5},{i:'list'}],
 body:area([row('Functional location*',i('1000-CW',{w:30,f4:1,n:1}),t('ระบบน้ำหล่อเย็น')),row('Valid From*',i('01.01.2027',{w:11}))],{lw:130})+
  box('Explosion',[cols(area([row('Levels above',i('0',{w:3,num:1})),row('Levels below',i('5',{w:3,num:1,n:2}))],{lw:120}),area([line(cb('Equipment installed',1,{n:3})),line(cb('Equipment hierarchy',1)),line(cb('BOM explosion',1,{n:4}))]))])+
  box('Parameters (for BOM explosion)',[row('Plant',i('',{w:5}))],{lw:120})}),
 notes:['ตำแหน่งบนสุดที่อยากเริ่มดู','<b>Levels below</b> จำนวนชั้นที่จะกางลงไป','<b>Equipment installed</b> และ <b>Equipment hierarchy</b> ติ๊กเพื่อให้เห็นเครื่องและเครื่องย่อย','<b>BOM explosion</b> ติ๊กเพื่อให้เห็นชิ้นส่วนของเครื่อง','<b>Execute</b> (F8) แสดงโครงสร้าง']},
{t:'โครงสร้าง',gui:win({title:'Functional Location Structure: Structure List',cmd:'IH01',menu:['Structure list','Edit','Goto','Extras','Environment','System','Help'],tc:'IH01',app:[{i:'pgd'},{i:'pgu'},'|',{i:'loc'},{i:'eq'}],
 body:area([row('Functional loc.',r('1000-CW',{w:24}),L('Valid From',70),r('01.01.2027',{w:11})),row('Description',r('ระบบน้ำหล่อเย็น',{w:42}))])+box('',[tree([
  {d:0,o:1,i:'loc',t:'1000-CW',s:'ระบบน้ำหล่อเย็น',n:1},{d:1,o:1,i:'loc',t:'1000-CW-P01',s:'ตำแหน่งปั๊มที่ 1',n:2},
  {d:2,o:1,i:'eq',t:'10000451',s:'ปั๊มน้ำหล่อเย็น',n:3},{d:3,i:'eq',t:'10000452',s:'มอเตอร์',n:4},
  {d:3,i:'mat',t:'60000101',s:'ซีลเพลา (Mechanical Seal)   1 SET',n:5},{d:3,i:'mat',t:'60000102',s:'Bearing   2 PC'},{d:3,i:'mat',t:'60000103',s:'ปะเก็น   1 SET'},
  {d:1,i:'loc',t:'1000-CW-P02',s:'ตำแหน่งปั๊มที่ 2'}])])}),
 notes:['กดเครื่องหมายหน้าบรรทัดเพื่อกางหรือพับชั้นล่าง','ตำแหน่ง (Functional Location) อยู่กับที่ในโครงสร้างโรงงาน','เครื่อง (Equipment) ที่ติดตั้งอยู่ที่ตำแหน่งนี้ตอนนี้','เครื่องย่อยของปั๊ม ในระบบผูกไว้กับปั๊ม ไม่ได้ผูกกับตำแหน่งโดยตรง','ชิ้นส่วนจาก BOM ของปั๊ม ใช้เลือกอะไหล่ในใบสั่งงาน']}]});

// ---------------------------------------------------------------- IB01
const BM=['Equipment BOM','Edit','Goto','Extras','Environment','System','Help'];
list.push({id:'ib01',short:'สร้าง BOM',codes:['IB01','IB02'],name:'สร้างหรือแก้รายการอะไหล่ (BOM) ของเครื่อง',plain:'สร้าง BOM ของเครื่อง',views:[
{t:'หน้าแรก',gui:win({title:'Create equipment BOM: Initial Screen',cmd:'IB01',menu:BM,tc:'IB01',minh:200,
 body:area([row('Equipment*',i('10000451',{w:18,n:1}),t('ปั๊มน้ำหล่อเย็น')),row('Plant',i('1000',{w:5,n:2})),row('BOM usage*',i('4',{w:3,n:3}),t('Plant maintenance'))],{lw:120})+box('Validity',[row('Change Number',i('',{w:13})),row('Valid From',i('01.01.2027',{w:11,n:4}))],{lw:110})}),
 notes:['เครื่องที่จะสร้างรายการอะไหล่ให้','<b>Plant</b> โรงงานที่ใช้ BOM ชุดนี้','<b>BOM usage</b> ใช้ 4 คืองานซ่อมบำรุง','<b>Valid From</b> วันที่เริ่มใช้ BOM นี้ ถ้าใส่วันในอนาคต ผู้วางแผนจะยังเลือกอะไหล่จากรายการนี้ไม่ได้']},
{t:'รายการอะไหล่',gui:win({title:'Create equipment BOM: General Item Overview',cmd:'IB01',std:{save:4},menu:BM,tc:'IB01',app:[{i:'doc'},{i:'trash'},'|',{i:'sum'}],
 body:area([row('Equipment',r('10000451',{w:18}),t('ปั๊มน้ำหล่อเย็น')),row('Plant',r('1000',{w:5}),t('โรงงานหลัก'))])+tabs(['Document','Material','General'],'General')+pane(grid([{t:'Item',w:44,ro:1},{t:'ICt',w:36,a:'c',n:1},{t:'Component',w:88,n:2},{t:'Component description'},{t:'Quantity',w:68,a:'num',n:3},{t:'Un',w:42},{t:'Valid From',w:80,ro:1},{t:'Valid To',w:80,ro:1}],[['0010','L','60000101','ซีลเพลา (Mechanical Seal)','1','SET','01.01.2027','31.12.9999'],['0020','L','60000102','Bearing','2','PC','01.01.2027','31.12.9999'],['0030','L','60000103','ปะเก็น','1','SET','01.01.2027','31.12.9999']],{blank:3}))}),
 notes:['<b>ICt</b> (Item Category) L&nbsp;คือของที่เก็บในคลัง ส่วน N&nbsp;คือของที่ไม่เก็บสต็อก ซื้อเมื่อจะใช้','<b>Component</b> รหัส Material ของอะไหล่','จำนวนที่ใช้ต่อเครื่องหนึ่งตัว ผู้วางแผนแก้ได้อีกครั้งในใบสั่งงาน','<b>Save</b> บันทึกแล้วผู้วางแผนเลือกอะไหล่จากรายการนี้ได้เลย']}]});

// ---------------------------------------------------------------- IE02
const ET=LT,EG={General:0,Location:1,Organization:2,Structure:3};
const EM=['Equipment','Edit','Goto','Extras','Structure','Environment','System','Help'];
const eh=(n,x={})=>area([line(L('Equipment'),r(x.no||'10000451',{w:18}),L('Category',62),r('M',{w:2}),t('Machines')),line(L('Description'),i(x.d||'ปั๊มน้ำหล่อเย็น',{w:42})),line(L('Status'),r(x.st||'INST',{w:18,n}),btn('',{i:'info'})),line(L('Valid From'),r('01.01.2027',{w:11}),`<span class="l" style="flex-basis:62px;margin-left:49px">Valid To</span>`,r('31.12.9999',{w:11}))],{lw:86});
const ew=(tail,b,o={})=>win(Object.assign({title:'Change Equipment'+(tail?': '+tail:''),cmd:'IE02',menu:EM,tc:'IE02',app:[{i:'list',t:'Class overview'},{t:'Measuring points/counters'}],body:b},o));
const stru=(n,o,x={})=>eh(0,x)+tabs(ET,'Structure',o||{})+pane(box('Structuring',[row('Functional loc.',r(x.fl!=null?x.fl:'1000-CW-P01',{w:30,n:n&&1}),t(x.fl!=null?'':'ตำแหน่งปั๊มที่ 1')),row('Superord.Equip.',r('',{w:18})),row('Position',r('',{w:5}),btn('',{i:'link',n:n&&2})),row('TechIdentNo.',i('',{w:25})),row('ConstType',i('PUMP-CW150',{w:18,n:n&&3}),t('รุ่นปั๊ม'))]));
list.push({id:'ie02i',codes:['IE02'],short:'ถอดและติดตั้ง',name:'ถอดหรือติดตั้งทีละเครื่อง',plain:'ถอดหรือติดตั้งเครื่อง',views:[
{t:'ถอดออก',lead:'เปิดข้อมูลเครื่องใน IE02 แล้วเลือกเมนู <b>Structure &gt; Change InstallLoc</b> จึงได้หน้าต่างนี้',gui:ew('',stru(),{std:{save:6},minh:318,pop:{title:'Change Equipment Installation Location',w:470,lw:140,body:[row('Equipment',r('10000451',{w:18}),t('ปั๊มน้ำหล่อเย็น')),row('Functional location',r('1000-CW-P01',{w:24,n:1})),row('Superior equipment',r('',{w:18})),row('Position',r('',{w:5})),row('Date',i('10.06.2027',{w:11,n:2})),row('Time',i('09:00:00',{w:9}))],btn:[btn('',{i:'ok',c:'g',n:5}),btn('Dismantle',{n:3}),btn('Dism. w. DataTransfer',{n:4})]}}),
 notes:['ตำแหน่งที่เครื่องติดตั้งอยู่ตอนนี้','ใส่วันและเวลาที่ถอดจริง ถ้าปล่อยว่าง ระบบใช้เวลาปัจจุบัน','<b>Dismantle</b> ถอดเลย เลือกไม่ได้ว่าข้อมูลช่องไหนจะติดไปกับเครื่อง','<b>Dism. w. DataTransfer</b> ถอดแล้วเลือกได้ว่าข้อมูลช่องไหนจะติดไปกับเครื่อง','กดตกลงเพื่อปิดหน้าต่างนี้ แล้วกลับไปหน้าข้อมูลเครื่อง','<b>Save</b> บันทึกข้อมูลเครื่องด้วย ถ้าไม่บันทึก การถอดยังไม่มีผล']},
{t:'ติดตั้งที่ใหม่',lead:'เปิดข้อมูลเครื่องใน IE02 แล้วเลือกเมนู <b>Structure &gt; Change InstallLoc</b> จึงได้หน้าต่างนี้',gui:ew('',stru(0,0,{no:'10000460',d:'ปั๊มสำรอง',st:'AVLB',fl:''}),{std:{save:6},minh:318,pop:{title:'Change Equipment Installation Location',w:470,lw:140,body:[row('Equipment',r('10000460',{w:18}),t('ปั๊มสำรอง')),row('Functional location',i('1000-CW-P01',{w:24,f4:1,n:1})),row('Superior equipment',i('',{w:18,f4:1})),row('Position',i('',{w:5})),row('Date',i('10.06.2027',{w:11,n:2})),row('Time',i('10:30:00',{w:9}))],btn:[btn('',{i:'ok',c:'g',n:5}),btn('Installation',{n:3}),btn('Install w. DataTransfer',{n:4})]}}),
 notes:['ตำแหน่งที่จะติดตั้ง ถ้าเป็นเครื่องย่อย ให้ใส่เครื่องแม่ที่ช่อง Superior equipment แทน','ใส่วันและเวลาที่ติดตั้งจริง','<b>Installation</b> ติดตั้งเลย เลือกไม่ได้ว่าช่องไหนจะรับค่าจากตำแหน่ง','<b>Install w. DataTransfer</b> เลือกทีละช่องว่าจะรับค่าจากตำแหน่ง (IL) หรือคงค่าของเครื่อง (EQ)','กดตกลงเพื่อปิดหน้าต่างนี้ แล้วกลับไปหน้าข้อมูลเครื่อง','<b>Save</b> บันทึกข้อมูลเครื่องด้วย ถ้าไม่บันทึก การติดตั้งยังไม่มีผล']}]});

// ---------------------------------------------------------------- IE4N
list.push({id:'ie4n',short:'ถอดเข้าคลัง',codes:['IE4N'],sk:true,name:'ถอดเครื่องแล้วเก็บเข้าคลังในขั้นเดียว',plain:'ถอดหรือติดตั้งเครื่องพร้อมรับเข้าหรือเบิกจากคลัง',views:[
{t:'',gui:win({title:'Equipment Dismantling with Goods Movement',cmd:'IE4N',std:{save:8},menu:['Edit','Goto','System','Help'],tc:'IE4N',app:[{i:'ok',t:'Check',n:7},{i:'list',t:'Application Log'},'|',{t:'Forced Installation/Dismantling'}],
 body:line(i('Dismantle Equipment with Material Movement',{w:46,dd:1,n:1}))+
  box('Dismantle Object',[cols(area([row('Equipment',i('10000451',{w:18,n:2}),t('ปั๊มน้ำหล่อเย็น')),row('Material',i('70000451',{w:18})),row('Serial number',i('451',{w:18}))]),area([row('Functional location',r('1000-CW-P01',{w:22,n:3})),row('Superior equipment',r('',{w:18}))],{lw:126}))])+
  cols(box('',[row('Reservation',i('',{w:12})),row('Movement type',i('',{w:4,n:4})),row('Reference order',i('',{w:13}))]),box('To',[row('Plant',i('1000',{w:5})),row('Storage location',i('0001',{w:5,n:5})),row('Valuation Type',i('',{w:11}))]))+
  tabs(['Account Assignment','Notification'],'Notification')+pane(cols(area([row('Event type',i('',{w:16,f4:1,n:6}))]),area([row('Part status',i('',{w:16,f4:1}))])))}),
 notes:['เลือกว่าจะถอดหรือติดตั้ง หน้าจอจะเปลี่ยนตามที่เลือก','<b>Equipment</b> ใส่เลขเครื่อง หรือใส่ Material คู่กับ Serial number แล้วกด Enter เครื่องที่จะเก็บเข้าคลังต้องมีทั้ง Material และ Serial number','ระบบบอกว่าตอนนี้เครื่องติดตั้งอยู่ที่ไหน','<b>Movement type</b> ใส่ตามที่ทีมคลังกำหนด หรืออ้างเลข Reservation แทน','คลังที่จะเก็บเครื่อง','<b>Event type</b> เหตุที่ถอด และ <b>Part status</b> สภาพของเครื่องที่ถอดออกมา เลือกจากรหัสที่บริษัทตั้งไว้','<b>Check</b> ลองถอดก่อนโดยยังไม่บันทึก','<b>Save</b> ถอดเครื่องและรับเข้าคลังในครั้งเดียว']}]});

list.push({id:'ie02',short:'ข้อมูลเครื่อง',codes:['IE02'],name:'ข้อมูลของเครื่องที่ส่งต่อไปใบแจ้งซ่อมและใบสั่งงาน',plain:'แก้ข้อมูล Equipment',views:[
{t:'General',lead:'หน้าแรกของ IE02 ถามเลขเครื่อง ใส่แล้วกด Enter จึงได้หน้านี้',gui:ew('General Data',eh(1)+tabs(ET,'General',EG)+pane(box('General data',[cols(area([row('Class',r('',{w:18})),row('Object type',i('PUMP',{w:10,f4:1}),t('ปั๊ม')),row('Authoriz. group',i('',{w:5})),row('Weight',i('185',{w:12,num:1}),i('KG',{w:3}))]),area([row('Size/dimens.',i('',{w:18})),row('Inventory no.',i('',{w:18})),row('Start-up date',i('01.01.2027',{w:11,n:2}))]))]),
  box('Reference data',[cols(area([row('AcquistnValue',i('',{w:14,num:1}),i('THB',{w:4}))]),area([row('Acquisition date',i('',{w:11}))]))]),
  box('Manufacturer data',[cols(area([row('Manufacturer',i('ผู้ผลิตตัวอย่าง',{w:18})),row('Model number',i('CW-150',{w:18})),row('ManufPartNo.',i('',{w:18}))]),area([row('ManufCountry',i('TH',{w:3})),row('Constr.yr/mth',i('2026',{w:4}),t('/'),i('11',{w:2})),row('ManufSerialNo.',i('SN-0451',{w:18,n:3}))]))]))),
 notes:['<b>Status</b> INST คือติดตั้งอยู่ที่ตำแหน่ง ถ้าเป็น AVLB คือยังไม่ได้ติดตั้ง','<b>Start-up date</b> วันที่เริ่มใช้เครื่อง ถ้าไม่ใส่ ระบบไม่นับการเสียครั้งแรกใน MTBR (เวลาเฉลี่ยระหว่างการเสียแต่ละครั้ง)','เลขของผู้ผลิต ใช้คุยเรื่องประกันและสั่งอะไหล่']},
{t:'Location',gui:ew('',eh()+tabs(ET,'Location',EG)+pane(box('Location data',[row('MaintPlant',r('1000',{w:5,n:1}),t('โรงงานหลัก')),row('Location',i('PUMP-RM',{w:11,n:2}),t('ห้องปั๊ม')),row('Room',i('',{w:9})),row('Plant section',i('PRA',{w:4,n:3}),t('ฝ่ายผลิต A')),row('Work center',i('',{w:9})),row('ABC indicator',i('A',{w:3,dd:1,n:4}),t('เครื่องสำคัญ')),row('Sort field',i('',{w:30}))]))),
 notes:['<b>MaintPlant</b> โรงงานที่เครื่องตั้งอยู่ แก้ในช่องนี้โดยตรงไม่ได้ ต้องถอดเครื่องออกจากตำแหน่งก่อน แล้วใช้เมนู Edit &gt; Change MaintPlant','<b>Location</b> พื้นที่ที่เครื่องตั้งอยู่ ในภาพคือห้องปั๊ม ช่างจึงรู้ว่าต้องไปที่ไหน','<b>Plant section</b> ฝ่ายผลิตที่ต้องประสาน','<b>ABC indicator</b> ความสำคัญของเครื่อง ใช้กรองและจัดลำดับงาน']},
{t:'Organization',gui:ew('',eh()+tabs(ET,'Organization',EG)+pane(box('Account assignment',[row('Company code',r('1000',{w:5}),t('บริษัทตัวอย่าง')),row('Asset',i('',{w:13}),t('/'),i('',{w:5})),row('Cost center',i('PROD-A',{w:11,n:1}),t('/'),r('1000',{w:5}),t('ฝ่ายผลิต')),row('WBS element',i('',{w:24}))]),box('Responsibilities',[row('Planning plant',i('1000',{w:5,n:2}),t('โรงงานหลัก')),row('Planner group',i('100',{w:4,n:3}),t('วางแผนงานเครื่องกล')),row('Main WorkCtr',i('MECH',{w:9,n:4}),t('/'),i('1000',{w:5}),t('ทีมช่างกล')),row('Catalog profile',i('PUMP',{w:10,n:5}),t('ชุดรหัสของปั๊ม'))]))),
 notes:['<b>Cost center</b> ผู้รับต้นทุน ระบบคัดลอกไปที่ใบสั่งงานและใช้สร้าง Settlement Rule','<b>Planning plant</b> โรงงานที่วางแผนซ่อมให้เครื่องนี้ ระบบคัดลอกไปที่ใบสั่งงาน และแก้ในใบสั่งงานไม่ได้หลังสร้างใบแล้ว','<b>Planner group</b> ทีมวางแผนที่รับงานของเครื่องนี้ ใบแจ้งซ่อมจะเข้าคิวของทีมนี้','<b>Main WorkCtr</b> ทีมที่รับผิดชอบ และเป็นค่าเริ่มต้นของทุก Operation','<b>Catalog profile</b> กำหนดรหัสอาการและสาเหตุที่ช่างเลือกได้']},
{t:'Structure',gui:ew('',stru(1,EG)),
 notes:['ตำแหน่งที่เครื่องติดตั้งอยู่ตอนนี้ แก้ในช่องนี้โดยตรงไม่ได้','ปุ่ม <b>Change InstLoc</b> เปิดหน้าต่างถอดและติดตั้ง ผลเหมือนเมนู Structure &gt; Change InstallLoc','<b>ConstType</b> รหัส Material ของรุ่นปั๊ม ปั๊มรุ่นเดียวกันใช้ BOM ชุดเดียวกันได้']}]});
module.exports=list;
