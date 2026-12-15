const {test} = require('node:test');
const assert = require('node:assert/strict');
const fs = require('node:fs');
const path = require('node:path');
function script(file) {
  const abap = fs.readFileSync(path.join(__dirname, '../src', file), 'utf8');
  const body = abap.split('  METHOD formula_script.')[1].split('  ENDMETHOD.')[0];
  return [...body.matchAll(/APPEND `(.*)` TO lt_js\./g)].map(m => m[1].replaceAll('``', '`')).join('\n');
}
const js = script('zcl_ace_mermaid.clas.abap');
const derive = new Function(js.split('function renderFormula')[0]+';return derive;')();
let index = 0;
const row = (code,...CALLS) => ({ID:++index, LINE:index, T:code.split(' '), CALLS});
const unit = (NAME,ROWS,CLS='Z',KIND='METHOD') => ({CLS,NAME,ROWS,PROG:'P',KIND});
const bind = (DIR,INNER,OUTER) => ({DIR,INNER,OUTER});
const call = (NAME,BINDINGS,CLASS='Z',EVENT='METHOD') => ({NAME,BINDINGS,CLASS,EVENT});
const model = (rows,...others) => ({CLS:'Z',NAME:'RUN',KIND:'METHOD',VAR:'RESULT',UNITS:[unit('RUN',rows),...others]});
const expr = (...args) => derive(model(...args)).root.expr;

test('standalone embeds the same formula engine', () => {
  assert.equal(script('z_ace_standalone.prog.abap'), js);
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
  assert.equal(derive(data).root.expr,'ONE OF [99 | 7]');
});
test('changing follows the preceding value in the caller of FORM', () => {
  const c = call('INC',[bind('C','CV','RESULT')],'','FORM');
  assert.equal(expr([row('RESULT = 2'),row('PERFORM INC CHANGING RESULT',c)],
    unit('INC',[row('CV = CV + 1')],'','FORM')), '2 + 1');
});
test('component transfer follows only matching SELECT fields', () => {
  const data=model([row('SELECT WEIGHT FROM SHIPMENTS INTO CORRESPONDING FIELDS OF @CTX'),
    row('CTX-AMOUNT = CTX-WEIGHT * 2'), row('RESULT = CTX')]);
  assert.equal(derive(data,'RESULT-AMOUNT').root.expr,'SHIPMENTS.WEIGHT * 2');
});
test('selected statement excludes later assignments', () => {
  const data=model([{...row('RESULT = 1'),IDX:10},{...row('RESULT = 2'),IDX:11}]);
  data.UPTO=10;
  assert.equal(derive(data).root.expr,'1');
});
test('named expression argument keeps its operators when bound', () => {
  const c=call('F',[bind('I','IV','X'),bind('E','RV','RESULT')]);
  assert.equal(expr([row('X = 3'),row('RESULT = F( IV = X + 5 )',c)],
    unit('F',[row('RV = IV * 2')])), '((3 + 5) * 2)');
});
test('rendered expression, source link and depth buttons work on the same tree', () => {
  const data=model([row('PRICE = 5'),row('RESULT = PRICE * COUNT')]);
  function el(tag){
    return {tag,children:[],style:{},appendChild(x){this.children.push(x);},
      set textContent(x){this.value=x;this.children=[];},get textContent(){return this.value;}};
  }
  const elements={tools:el('div'),result:el('section'),tree:el('div'),model:{textContent:JSON.stringify({MODEL:data})}};
  new Function('document',js)({getElementById:key=>elements[key],createElement:el});
  const btn=name=>elements.tools.children.find(child=>child.textContent===name);
  const depth=elements.tools.children.at(-1);
  depth.children.at(-1).onclick();
  assert.equal(depth.children.at(-1).textContent,'Expand all');
  btn('Expression').onclick();
  assert.equal(elements.result.children[1].textContent,'RESULT = 5 * COUNT');
  assert.equal(elements.tree.children[0].children[0].href,'sapevent:acecalc_'+data.UNITS[0].ROWS[0].ID);
  btn('Derivation').onclick();
  assert.equal(elements.tree.children[0].tag,'ul');
});
test('branches retain possible sources, recursion is bounded, foreign classes stay unresolved', () => {
  assert.match(expr([row('RESULT = 1'),row('IF FLAG = 1'),row('RESULT = 2'),row('ENDIF')]),/ONE OF.*2.*1/);
  const c=call('RUN',[bind('E','RESULT','RESULT')]);
  assert.equal(derive(model([row('RESULT = RUN( )',c)])).truncated,true);
  assert.match(expr([row('RESULT = X=>RUN( )',{...c,CLASS:'X'})]),/X=>RUN/);
});
