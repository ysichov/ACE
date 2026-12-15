// Embed the offline viewer in both ACE distributions. No script or network dependency at runtime.
const fs=require('node:fs'),path=require('node:path');
const read=file=>fs.readFileSync(path.join(__dirname,file),'utf8').replace(/\r/g,'');
const html=read('history.html').replace('/* HISTORY_JS */',()=>read('history-view.js'));
const lines=html.trim().split('\n').map(line=>{
  const parts=line.match(/.{1,175}/gu)||[''];
  return '    APPEND '+parts.map(p=>'`'+p.replaceAll('`','``')+'`').join(' &&\n           ')+' TO lt_page.';
}).join('\n');
for(const file of ['zcl_ace_window.clas','z_ace_standalone.prog']){
  const name='../src/'+file+'.abap';
  const s=read(name);
  const start=s.indexOf('    " BEGIN ACE HISTORY HTML');
  const end=s.indexOf('    " END ACE HISTORY HTML',start);
  if(start<0||end<0)throw Error('Missing History markers');
  fs.writeFileSync(path.join(__dirname,name),s.slice(0,start)+'    " BEGIN ACE HISTORY HTML\n'+lines+'\n'+s.slice(end));
}
