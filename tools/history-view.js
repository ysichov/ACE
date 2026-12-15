// Smart Debugger's recorded stops, replayed without a live TPDA session.
function recording(raw) {
  const ace = raw && raw.SESSION;
  if (!raw || !(ace ? ace.FORMAT === 'ace-session/1' : raw.format === 'sap-gui-run/1'))
    throw Error('Choose an ACE session or SAP-GUI-MCP run JSON file.');
  const input = ace ? ace.STEPS : raw.steps;
  if (!Array.isArray(input) || !input.length) throw Error('No recorded stops.');
  const changes = new Map(), globals = new Map(), stack = [], steps = [];
  if (ace) for (const item of ace.CHANGES || []) {
    if (!changes.has(item.STEP)) changes.set(item.STEP, []);
    changes.get(item.STEP).push({name:item.NAME, scope:item.SCOPE, instance:item.INSTANCE,
      value:item.VALUE, preview:item.PREVIEW, removed:item.REMOVED === 'X'});
  }
  function scope(program) {
    if (!globals.has(program)) globals.set(program,new Map());
    return globals.get(program);
  }
  for (const row of input) {
    const s = ace ? {step:row.STEP,level:row.STACKLEVEL,program:row.PROGRAM,include:row.INCLUDE,line:row.LINE,
      call:row.ACTIVATION,event:row.EVENTNAME,event_type:row.EVENTTYPE,code:row.CODE,changes:changes.get(row.STEP)||[]} : row;
    if (!Number.isInteger(s.step) || !Number.isInteger(s.level) || !Number.isInteger(s.line) ||
        typeof s.program!=='string' || !Array.isArray(s.changes) || (steps.length && s.step<=steps[steps.length-1].step))
      throw Error('Invalid stop or step order.');
    const i=steps.length;
    const source=raw.sources && raw.sources[s.include];
    if (Array.isArray(source)) s.code=source[s.line-1];
    s.title=s.program.split('=')[0]+' / '+(s.event||s.event_type||'')+'  L'+s.line;
    while (stack.length && stack[stack.length-1].level>s.level) stack.pop();
    let prev=stack[stack.length-1];
    if (prev && prev.level===s.level) stack.pop();
    else prev=null;
    const same=prev && prev.program===s.program && prev.event===s.event && prev.event_type===s.event_type &&
      (ace && !s.call ? row.FIRST!=='X' && !prev.last : s.call===prev.call);
    s.frame=same ? prev.frame : new Map();
    s.last=ace && row.LAST==='X';
    s.parent=stack[stack.length-1]||null;
    s.index=i;
    stack.push(s);
    for (const c of s.changes) {
      if (!c || typeof c.name!=='string') throw Error('Invalid recorded variable.');
      const bag=['GLOBAL','CLASS'].includes(c.scope)?scope(s.program):s.frame;
      const key=JSON.stringify([c.scope||'',c.name,c.instance||'']);
      if(!bag.has(key))bag.set(key,[]);
      const list=bag.get(key);
      const old=list[list.length-1];
      const point={index:i,name:c.name,scope:c.scope||'',instance:c.instance||'',removed:c.removed,
        value:c.value,old:c.old!==undefined?c.old:old&&!old.removed?old.value:undefined,
        by:c.by_line?c.by_include+':'+c.by_line:same?prev.include+':'+prev.line:''};
      if(ace && c.preview){
        point.rows=JSON.parse(c.preview).ROWS;
        if(!Array.isArray(point.rows))throw Error('Invalid table preview.');
      }
      if(Array.isArray(c.rows)){
        const rows=old&&old.rows||[];
        const start=c.from-1;
        if(!Number.isInteger(start)||!Number.isInteger(c.deleted)||start<0||c.deleted<0||start+c.deleted>rows.length)
          throw Error('Missing table snapshot for '+c.name);
        point.rows=rows.slice(0,start).concat(c.rows,rows.slice(start+c.deleted));
        if(point.rows.length!==c.count)throw Error('Incomplete table history for '+c.name);
        point.value=point.rows.length+' rows';
      }
      list.push(point);
    }
    steps.push(s);
  }
  function at(i){
    const step=steps[i], frames=[],values=[];
    for(let f=step;f;f=f.parent)frames.unshift(f);
    for(const bag of [step.frame,scope(step.program)])for(const list of bag.values()){
      let lo=0,hi=list.length;
      while(lo<hi){const mid=(lo+hi)>>1;if(list[mid].index<=i)lo=mid+1;else hi=mid;}
      if(lo&&!list[lo-1].removed)values.push({point:list[lo-1],history:list});
    }
    return {step,frames,values};
  }
  return {steps,at,caption:ace?[ace.SYSTEM,ace.CLIENT,ace.CREATED].join(' '):
    [raw.system,raw.client,raw.created,raw.complete===false?'Incomplete':'',raw.values_truncated?'Values truncated':''].join(' ')};
}

function showRecording(raw){
  const run=recording(raw),steps=run.steps;
  const el=id=>document.getElementById(id);
  function put(parent,tag,text,cls){
    const node=document.createElement(tag);node.textContent=text;
    if(cls)node.className=cls;
    parent.appendChild(node);return node;
  }
  function jump(parent,label,index,cls){
    const b=put(parent,'button',label,cls);b.onclick=()=>go(index);return b;
  }
  const slider=el('slider'), filter=el('filter'), detail=el('detail');
  slider.max=steps.length-1;
  let current=0,picked='';
  el('caption').textContent=run.caption;
  function inspect(entry){
    detail.textContent='';
    put(detail,'h3',entry.point.name+' / recorded changes');
    entry.history.forEach(p=>{
      const b=jump(detail,'#'+steps[p.index].step+'   '+(p.old===undefined?'':p.old+' → ')+(p.removed?'removed':p.value),p.index,p.index===entry.point.index?'active':'');
      b.title=p.by?'Changed at '+p.by:'First observation';
    });
    if(entry.point.rows)put(detail,'pre',JSON.stringify(entry.point.rows,null,2));
  }
  function go(index){
    current=Math.max(0,Math.min(index,steps.length-1));
    const {step,frames,values}=run.at(current);
    slider.value=current;
    el('prev').disabled=current===0;el('next').disabled=current===steps.length-1;
    el('position').textContent=(current+1)+' / '+steps.length;
    el('location').textContent=step.include+' : '+step.line;
    el('code').textContent=step.code||'Source line not recorded';
    const stack=el('stack'), timeline=el('timeline'), vars=el('vars');
    stack.textContent='';timeline.textContent='';vars.textContent='';detail.textContent='';
    frames.forEach(f=>jump(stack,f.title,f.index,f===step?'active':''));
    for(let i=Math.max(0,current-15);i<=Math.min(current+15,steps.length-1);i++){
      const s=steps[i],b=jump(timeline,'#'+s.step+'  '+s.title,i,current===i?'active':'');
      b.title=s.code||s.include;
      if(i===current)timeline.scrollTop=b.offsetTop-timeline.clientHeight/2;
    }
    const q=filter.value.toUpperCase();
    values.sort((a,b)=>Number(b.point.index===current)-Number(a.point.index===current)||a.point.name.localeCompare(b.point.name));
    let visible=0;
    for(const entry of values){
      const p=entry.point;
      if(!p.name.toUpperCase().includes(q)||el('changed').checked&&p.index!==current)continue;
      const tr=put(vars,'tr','',p.index===current?'changed':'');
      put(tr,'td',p.scope);put(tr,'td',p.name+(p.instance?' ['+p.instance+']':''));
      put(tr,'td',p.index===current&&p.old!==undefined?p.old:'');put(tr,'td',p.value);
      tr.onclick=()=>{picked=entry.history;inspect(entry);};
      if(picked===entry.history)inspect(entry);
      visible++;
    }
    el('empty').hidden=visible>0;
  }
  el('prev').onclick=()=>go(current-1);el('next').onclick=()=>go(current+1);
  slider.oninput=()=>go(Number(slider.value));
  filter.oninput=el('changed').onchange=()=>go(current);
  go(0);
}
