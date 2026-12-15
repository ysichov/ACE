const {test}=require('node:test');
const assert=require('node:assert/strict');
const fs=require('node:fs'),path=require('node:path');
const read=file=>fs.readFileSync(path.join(__dirname,'..',file),'utf8').replace(/\r/g,'');
function extract(file){
  const block=read('src/'+file+'.abap').split('" BEGIN ACE HISTORY HTML')[1].split('" END ACE HISTORY HTML')[0];
  const joined=block.replace(/\x60 &&\n +\x60/g,'');
  return [...joined.matchAll(/APPEND \x60(.*)\x60 TO lt_page\./g)].map(m=>m[1].replaceAll('\x60\x60','\x60')).join('\n');
}
const html=extract('zcl_ace_window.clas');
const script=html.split('<script>')[1].split('</script>')[0];
const recording=new Function(script.split('const input=document')[0]+';return recording')();
function stop(STEP,STACKLEVEL,EVENTNAME,FIRST=''){
  return {STEP,STACKLEVEL,PROGRAM:'ZTEST',INCLUDE:'ZTEST',LINE:STEP+10,EVENTNAME,FIRST,CODE:'WRITE value.'};
}
const change=(STEP,VALUE,SCOPE='LOCAL',NAME='X')=>({STEP,VALUE,NAME,SCOPE});
const session={SESSION:{FORMAT:'ace-session/1',STEPS:[
  stop(1,1,'START-OF-SELECTION'),stop(2,2,'RUN','X'),stop(4,2,'RUN'),stop(5,1,'START-OF-SELECTION'),
  stop(6,2,'RUN','X'),stop(7,2,'RUN')
],CHANGES:[change(1,'caller'),change(1,'global','GLOBAL','G'),change(2,'first'),change(4,'updated'),
  change(6,'second'),{...change(7,''),REMOVED:'X'}]}};
test('embedded viewer matches source and standalone distribution',()=>{
  assert.equal(html,extract('z_ace_standalone.prog'));
  assert.equal(html,read('tools/history.html').trim().replace('/* HISTORY_JS */',()=>read('tools/history-view.js')));
  new Function(script);
});
test('stack, reverse seek, repeated calls, deletions and globals',()=>{
  const run=recording(session);
  const at=i=>run.at(i).values.map(e=>e.point.value);
  assert.deepEqual(at(4),['second','global']);
  assert.deepEqual(at(3),['caller','global']);
  assert.deepEqual(at(2),['updated','global']);
  assert.deepEqual(at(1),['first','global']);
  assert.deepEqual(at(5),['global']);
  assert.equal(run.at(2).values[0].point.old,'first');
  assert.equal(run.at(4).values[0].point.old,undefined);
  assert.deepEqual(run.at(2).frames.map(s=>s.step),[1,4]);
});
test('SAP-GUI-MCP history preserves old values, source and table deltas',()=>{
  const row=(step,changes)=>({step,level:1,program:'P',include:'I',line:step,event:'RUN',call:1,changes});
  const run=recording({format:'sap-gui-run/1',complete:true,sources:{I:['before','after']},steps:[
    row(1,[{name:'T',from:1,deleted:0,rows:[1,2],count:2}]),
    row(2,[{name:'T',from:2,deleted:1,rows:[3,4],count:3},{name:'V',value:'2',old:'1',by_include:'I',by_line:1}])
  ]});
  assert.deepEqual(run.at(1).values[0].point.rows,[1,3,4]);
  assert.deepEqual(run.at(0).values[0].point.rows,[1,2]);
  assert.equal(run.at(1).values[1].point.by,'I:1');
  assert.equal(run.at(1).step.code,'after');
});
test('rejects invalid inputs and keeps table previews',()=>{
  assert.throws(()=>recording({format:'unrelated'}));
  assert.throws(()=>recording({SESSION:{...session.SESSION,STEPS:[]}}));
  const value={...change(1,'1 rows'),PREVIEW:'{"ROWS":[{"FIELD":"<script>"}]}'};
  const run=recording({SESSION:{...session.SESSION,CHANGES:[value]}});
  assert.equal(run.at(0).values[0].point.rows[0].FIELD,'<script>');
});
test('open file, navigate with arrows and slider, inspect changes, filter',()=>{
  const elements={};
  function element(){return {children:[],appendChild(n){this.children.push(n);},value:'',set textContent(t){this.text=t;this.children=[];}};}
  const document={getElementById(id){return elements[id]??=element();},createElement:element};
  class Reader{readAsText(file){this.result=file;this.onload();}}
  new Function('document','FileReader',script)(document,Reader);
  elements.file.files=[JSON.stringify(session)];
  elements.file.onchange();
  assert.equal(elements.viewer.hidden,false);
  assert.equal(elements.position.text,'1 / 6');
  elements.next.onclick();
  assert.equal(elements.location.text,'ZTEST : 12');
  elements.slider.value='2';elements.slider.oninput();
  elements.vars.children[0].onclick();
  assert.match(elements.detail.children[2].text,/first → updated/);
  elements.detail.children[1].onclick();
  assert.equal(elements.position.text,'2 / 6');
  elements.filter.value='nothing';elements.filter.oninput();
  assert.equal(elements.empty.hidden,false);
  elements.prev.onclick();assert.equal(elements.prev.disabled,true);
});
