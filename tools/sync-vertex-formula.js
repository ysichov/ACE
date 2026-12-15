// Run with node tools/sync-vertex-formula.js [path to VERTEX] after updating VERTEX.
const fs = require('node:fs');
const path = require('node:path');
const root = path.resolve(__dirname,'..');
const vertex = path.resolve(process.argv[2] || path.join(root,'../VERTEX'));
const read = file => fs.readFileSync(file,'utf8').replace(/\r/g,'');
const source = name => read(path.join(vertex,'vscode',name+'.js'));
const model = source('value-origin-model');
const modules = {
  'value-origin-tokens':source('value-origin-tokens'),
  'value-origin-model':model.slice(model.indexOf('const U ='),model.indexOf('function callOf('))+
    '\nmodule.exports={assignment,variablePaths};',
  // SAP's scanner already supplies statement boundaries. Use VERTEX's punctuation adapter.
  'value-origin-linter':"module.exports={parsedTokens:require('./value-origin-tokens').tokenize};",
  'value-origin-formula':source('value-origin-formula'),
  'html-escape':source('html-escape'),
  'value-origin-formula-html':source('value-origin-formula-html')
};
let bundle = '/* VERTEX\n'+read(path.join(vertex,'LICENSE'))+'\n*/\n'+
  'const vertex=(function(){const modules={},process={env:{}};function require(id){return modules[id];}\n';
for(const [id,body] of Object.entries(modules)){
  bundle+="modules['./"+id+"']=(function(module){\n"+body+"\nreturn module.exports;})({exports:{}});\n";
}
bundle+="return {...require('./value-origin-formula'),...require('./value-origin-formula-html')};})();";
if(/<\/script/i.test(bundle))throw Error('Unsafe script delimiter');
new Function(bundle);
function append(line){
  const pieces=[];
  let value='';
  for(const ch of line){
    if(value.length>=190){pieces.push(value);value='';}
    value+=ch==='`'?'``':ch;
  }
  pieces.push(value);
  return '    APPEND '+pieces.map(p=>'`'+p+'`').join(' &&\n           ')+' TO lt_js.';
}
const lines=bundle.split('\n').map(append).join('\n');
for(const name of ['zcl_ace_mermaid.clas','z_ace_standalone.prog']){
  const file=path.join(root,'src',name+'.abap');
  const text=read(file);
  const first=text.indexOf('    APPEND `function renderFormula(data)');
  const end=text.indexOf('    rv_js = concat_lines_of(',first);
  if(first<0||end<0)throw Error('Missing formula anchors');
  const view=read(path.join(__dirname,'formula-view.js')).trim().split('\n').map(append).join('\n');
  fs.writeFileSync(file,text.slice(0,first)+view+'\n'+lines+'\n'+append("renderFormula(JSON.parse(document.getElementById('model').textContent).MODEL);")+'\n'+text.slice(end));
}
