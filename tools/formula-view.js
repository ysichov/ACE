function renderFormula(data) {
  const tools=document.getElementById('tools'), result=document.getElementById('result'), tree=document.getElementById('tree');
  function put(parent,tag,text){
    const el=document.createElement(tag);
    el.textContent=text||'';
    parent.appendChild(el);
    return el;
  }
  let name=data.VAR, mode='Derivation', depth=1, model, graph, derivation;
  put(tools,'strong',(data.CLS||data.KIND)+' / '+data.NAME);
  const select=put(tools,'select');
  const buttons=['Derivation','Expression','Optimized'].map(label=>{
    const button=put(tools,'button',label);
    button.onclick=()=>{mode=label;draw();};
    return button;
  });
  const controls=put(tools,'label',' Depth ');
  const less=put(controls,'button','-'), count=put(controls,'small'), more=put(controls,'button','+'), all=put(controls,'button');
  less.onclick=()=>{depth=Math.max(0,depth-1);expand();};
  more.onclick=()=>{depth=Math.min(derivation.maxLevel,depth+1);expand();};
  all.onclick=()=>{depth=depth>=derivation.maxLevel?0:derivation.maxLevel;expand();};
  function expand(){
    count.textContent=' '+depth+' / '+derivation.maxLevel+' ';
    all.textContent=depth>=derivation.maxLevel?'Collapse all':'Expand all';
    tree.querySelectorAll('details[data-level]').forEach(el=>{el.open=Number(el.dataset.level)<depth;});
  }
  function draw(){
    tree.textContent='';result.textContent='';
    buttons.forEach(btn=>btn.className=mode===btn.textContent?'active':'');
    controls.style.display=mode==='Derivation'?'':'none';
    tree.className=mode==='Derivation'&&data.DIRECTION==='LR'?'lr':'';
    if(model.truncated)put(result,'small','Analysis limit reached. Some inputs could not be resolved.');
    if(mode==='Derivation'){
      tree.innerHTML=vertex.formulaPane(graph,derivation);
      expand();
    }else{
      tree.innerHTML=vertex.expressionPane(derivation);
      tree.querySelectorAll('.vx-analysis-whole,.vx-analysis-optimized').forEach(el=>{
        el.hidden=el.classList.contains('vx-analysis-whole')!==(mode==='Expression');
      });
    }
  }
  tree.onclick=event=>{
    const button=event.target.closest('button[data-node]');
    if(!button)return;
    event.preventDefault();
    const id=graph.links[button.dataset.node];
    if(id)window.location.href='sapevent:acecalc_'+id;
  };
  function analyze(){
    model=derive(data,name);
    graph=vertexGraph(model,name,data);
    derivation=vertex.formula(graph);
    depth=Math.min(1,derivation.maxLevel);
    draw();
  }
  analyze();
  const fields=new Set([name]);
  model.units.forEach(u=>u.ROWS.forEach(s=>s.T.forEach(t=>{
    if(t.startsWith(data.VAR+'-')&&/^[\w-]+$/.test(t))fields.add(t);
  })));
  fields.forEach(x=>put(select,'option',x));
  select.onchange=()=>{name=select.value;analyze();};
}

// Only bridge the SAP scan to the graph contract. VERTEX owns both readings.
function vertexGraph(model,name,data){
  const nodes=[],edges=[],links={},cache=new Map();
  function add(kind,text,site){
    const u=site&&site.unit;
    const node={id:'n'+nodes.length,kind,text,source:u&&(u.INC||u.PROG),line:site&&site.LINE,
      location:u?(u.CLS||u.PROG)+'->'+u.NAME:''};
    if(site)links[node.id]=site.ID;
    nodes.push(node);
    return node;
  }
  function edge(a,b,label='operand'){edges.push({from:a.id,to:b.id,label});}
  function value(n,operand){
    let byName=cache.get(n);
    if(!byName){byName=new Map();cache.set(n,byName);}
    if(byName.has(operand))return byName.get(operand);
    const v=add('value',operand,n.site);
    byName.set(operand,v);
    function define(branch){
      if(branch.alternatives){branch.kids.forEach(define);return;}
      if(!branch.site)return;
      const s=branch.site;
      if(branch.transfer){
        branch.kids.forEach(define);
        return;
      }
      const sql=s.T[0]==='SELECT';
      const statement=branch.raw||s.T.join(' ')+'.';
      const d=add(sql?'select':'calculation',statement,s);
      edge(d,v,'definition');
      for(const condition of s.conditions||[])edge(add('condition',condition,s),d,'execution condition');
      branch.kids.forEach((child,i)=>{
        const read=branch.reads&&branch.reads[i]||child.variable||child.label;
        edge(value(child,read),d);
      });
    }
    define(n);
    return v;
  }
  const root=value(model.root,name);
  const selected=model.units[0]?.ROWS.find(s=>s.IDX===data.UPTO);
  links.formularoot=selected?.ID||links[root.id];
  return {root:root.id,selectedVariable:name,selectedProgram:data.CLS||model.units[0]?.PROG,
    selectedSource:data.INC,selectedLine:selected?.LINE,nodes,edges,links,pipeline:data.PIPELINE};
}
