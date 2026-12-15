const {test} = require('node:test');
const assert = require('node:assert/strict');
const fs = require('node:fs');
const path = require('node:path');
function script(file) {
  const abap = fs.readFileSync(path.join(__dirname, '../src', file), 'utf8');
  const body = abap.split('  METHOD formula_script.')[1].split('  ENDMETHOD.')[0];
  const joined = body.replace(/` &&\s*\n +`/g,'');
  return [...joined.matchAll(/APPEND `(.*)` TO lt_js\./g)].map(m => m[1].replaceAll('``', '`')).join('\n');
}
const js = script('zcl_ace_mermaid.clas.abap');
const {derive,vertexGraph,vertex}=new Function(js.slice(0,js.lastIndexOf('renderFormula(JSON'))+
  ';return {derive,vertexGraph,vertex};')();
function formula(data) { return vertex.formula(vertexGraph(derive(data),data.VAR,data)); }
let index = 0;
const row = (code,...CALLS) => ({ID:++index, LINE:index, T:code.split(' '), CALLS});
const unit = (NAME,ROWS,CLS='Z',KIND='METHOD') => ({CLS,NAME,ROWS,PROG:'P',KIND});
const bind = (DIR,INNER,OUTER) => ({DIR,INNER,OUTER});
const call = (NAME,BINDINGS,CLASS='Z',EVENT='METHOD') => ({NAME,BINDINGS,CLASS,EVENT});
const model = (rows,...others) => ({CLS:'Z',NAME:'RUN',KIND:'METHOD',VAR:'RESULT',UNITS:[unit('RUN',rows),...others]});
const expr = (...args) => formula(model(...args)).expression.text.slice('RESULT = '.length);

test('standalone embeds the same formula engine', () => {
  assert.equal(script('z_ace_standalone.prog.abap'), js);
});
test('START-OF-SELECTION follows the amount field through NEW facade( )->run( )', () => {
  for (const chain of ['ZCL_CALC_FACADE( )->RUN(', 'ZCL_CALC_FACADE( ) ->RUN(']) {
    const run = call('RUN', [bind('I','IV_SCENARIO','LV_SCENARIO'),bind('E','RS_RESULT','LS_RESULT')], 'ZCL_CALC_FACADE');
    const event = unit('START-OF-SELECTION', [
      row('DATA(LV_SCENARIO) = 5'),
      row('DATA(LS_RESULT) = NEW '+chain+' IV_SCENARIO = LV_SCENARIO )',run),
      row('WRITE LS_RESULT-AMOUNT')
    ], '', 'EVENT');
    const facade = unit('RUN', [row('LS_CONTEXT-AMOUNT = IV_SCENARIO * 2'),
      row('LS_CONTEXT-CURRENCY = EUR'),row('RS_RESULT = LS_CONTEXT')], 'ZCL_CALC_FACADE');
    const data = {CLS:'', KIND:'EVENT', NAME:event.NAME, VAR:'LS_RESULT-AMOUNT', UNITS:[event,facade]};
    const result = derive(data);
    assert.equal(result.root.site.ID,event.ROWS[1].ID);
    assert.match(formula(data).expression.text,/LS_RESULT-AMOUNT = 5 \* 2/);
  }
});
test('last write, inline declarations, compound updates and precedence', () => {
  assert.equal(expr([row('X = 1'),row('X = 2'),row('DATA(Y) = X + 3'),row('Y *= 4'),row('RESULT = Y')]), '(2 + 3) * 4');
});
test('one selected call site binds its own input and returning value', () => {
  const step = (x,out) => call('DOUBLE',[bind('I','IV',x),bind('E','RV',out)],'B');
  const rows = [row('X = 7'),row('OTHER = B=>DOUBLE( 99 )',step('99','OTHER')),
    row('RESULT = 1 + B=>DOUBLE( X )',step('X','RESULT'))];
  const fn = unit('DOUBLE',[row('RV = IV * 2')],'B');
  assert.equal(expr(rows,fn),'1 + (7 * 2)');
  const data = model(rows,fn);
  Object.assign(data,{CLS:'B',NAME:'DOUBLE',VAR:'IV'});
  assert.equal(formula(data).expression.text,'IV = {99 | 7}');
});
test('changing follows the preceding value in the caller of FORM', () => {
  const c = call('INC',[bind('C','CV','RESULT')],'','FORM');
  assert.equal(expr([row('RESULT = 2'),row('PERFORM INC CHANGING RESULT',c)],
    unit('INC',[row('CV = CV + 1')],'','FORM')), '2 + 1');
});
test('component transfer follows only matching SELECT fields', () => {
  const data=model([row('SELECT WEIGHT FROM SHIPMENTS INTO CORRESPONDING FIELDS OF @CTX'),
    row('CTX-AMOUNT = CTX-WEIGHT * 2'), row('RESULT = CTX')]);
  assert.equal(formula({...data,VAR:'RESULT-AMOUNT'}).expression.text,'RESULT-AMOUNT = WEIGHT * 2');
});
test('selected statement excludes later assignments', () => {
  const data=model([{...row('RESULT = 1'),IDX:10},{...row('RESULT = 2'),IDX:11}]);
  data.UPTO=10;
  assert.equal(formula(data).expression.text,'RESULT = 1');
});
test('named expression argument keeps its operators when bound', () => {
  const c=call('F',[bind('I','IV','X'),bind('E','RV','RESULT')]);
  assert.equal(expr([row('X = 3'),row('RESULT = F( IV = X + 5 )',c)],
    unit('F',[row('RV = IV * 2')])), '(3 + 5) * 2');
});
test('rendered expression, source link and depth buttons work on the same tree', () => {
  const data=model([row('PRICE = 5'),row('RESULT = PRICE * COUNT')]);
  function el(tag){
    return {tag,children:[],style:{},querySelectorAll(){return [];},appendChild(x){this.children.push(x);},
      set textContent(x){this.value=x;this.children=[];},get textContent(){return this.value;}};
  }
  const elements={tools:el('div'),result:el('section'),tree:el('div'),model:{textContent:JSON.stringify({MODEL:data})}};
  new Function('document',js)({getElementById:key=>elements[key],createElement:el});
  const btn=name=>elements.tools.children.find(child=>child.textContent===name);
  const depth=elements.tools.children.at(-1);
  depth.children.at(-1).onclick();
  assert.equal(depth.children.at(-1).textContent,'Collapse all');
  btn('Expression').onclick();
  assert.match(elements.tree.innerHTML,/RESULT = 5 \* COUNT/);
  assert.match(elements.tree.innerHTML,/vx-analysis-optimized/);
  btn('Optimized').onclick();
  assert.equal(btn('Optimized').className,'active');
  btn('Derivation').onclick();
  assert.match(elements.tree.innerHTML,/data-formula-node/);
  const graph=vertexGraph(derive(data),data.VAR,data);
  const linkId=graph.nodes.find(n=>n.text==='PRICE = 5.').id;
  global.window={location:{}};
  try {
    elements.tree.onclick({target:{closest:()=>({dataset:{node:linkId}})},preventDefault(){}});
    assert.equal(window.location.href,'sapevent:acecalc_'+data.UNITS[0].ROWS[0].ID);
  } finally { delete global.window; }
});
test('branches retain possible sources, recursion is bounded, foreign classes stay unresolved', () => {
  assert.match(expr([row('RESULT = 1'),row('IF FLAG = 1'),row('RESULT = 2'),row('ENDIF')]),/2 when FLAG = 1 .*1 otherwise/);
  const c=call('RUN',[bind('E','RESULT','RESULT')]);
  assert.equal(derive(model([row('RESULT = RUN( )',c)])).truncated,true);
  assert.equal(formula(model([row('RESULT = X=>RUN( )',{...c,CLASS:'X'})])).expression,null);
});

const referencePath = process.env.VERTEX_VSCODE;
const fixtures = () => [
  model([row('X = CONV DECFLOAT34( PRICE ) * QTY'),row('RESULT = X + X * RATE')]),
  model([row('SELECT SINGLE PRICE FROM ZT INTO @PRICE WHERE ID = @KEY'),row('RESULT = PRICE * QTY')]),
  model([row('RESULT = 1'),row('IF FLAG = 1'),row('RESULT = 2'),row('ENDIF')]),
  model([row('LV_BASE = WEIGHT * DISTANCE / 1000'),row('TAX = LV_BASE * RATE'),row('RESULT = LV_BASE + TAX')]),
  model([row('X = 3'),row('RESULT = F( IV = X + 5 )',call('F',[bind('I','IV','X'),bind('E','RV','RESULT')]))],
    unit('F',[row('RV = IV * 2')]))
];
test('original VERTEX arithmetic, guards and named inputs',()=>{
  const results=fixtures().map(f=>formula(f).expression);
  assert.doesNotMatch(results[0].text,/CONV|DECFLOAT/);
  assert.match(results[0].text,/PRICE .* QTY/);
  assert.match(results[1].where[0].text,/PRICE FROM ZT/);
  assert.match(results[2].text,/when FLAG = 1/);
  const optimized=results[3].optimized.steps;
  assert.equal(optimized.filter(step=>step.variable==='LV_BASE').length,1);
  assert.ok(optimized[1].text.includes(optimized[0].name));
  assert.ok(optimized[2].text.includes(optimized[0].name));
  assert.match(results[4].text,/3 .* 5/);
  for(const exp of results)assert.ok(exp.optimized.steps.length);
});
test('matches original VERTEX on the same graphs',{skip:!referencePath},()=>{
  const original=require(path.resolve(referencePath,'value-origin-formula.js'));
  const view=require(path.resolve(referencePath,'value-origin-formula-html.js'));
  for(const data of fixtures()){
    const g=vertexGraph(derive(data),data.VAR,data);
    const expected=original.formula(g);
    const actual=vertex.formula(g);
    assert.deepEqual(actual,expected);
    assert.equal(vertex.expressionPane(actual),view.expressionPane(expected));
    assert.equal(vertex.formulaPane(g,actual),view.formulaPane(g,expected));
  }
  const steps=[{modifier_class:'FUEL',step_no:1},{modifier_class:'TAX',step_no:2}];
  const tree={children:['TAX','DISCOUNT','FUEL','BASE'].map(cls=>({
    of:'AMOUNT',location:cls+'->'+(cls==='BASE'?'RUN':'APPLY'),children:[]
  }))};
  const copy=structuredClone(tree);
  assert.deepEqual(vertex.sequence(tree,steps),original.sequence(copy,steps));
  assert.deepEqual(tree,copy);
});
