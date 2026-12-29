const {test}=require('node:test');
const assert=require('node:assert/strict');
const vm=require('node:vm');
const fs=require('node:fs');
const path=require('node:path');
const deq=(a,b,m)=>assert.deepEqual(JSON.parse(JSON.stringify(a)),JSON.parse(JSON.stringify(b)),m);
const code=fs.readFileSync(path.join(__dirname,'../src/Code.gs'),'utf8');

// Minimal in-memory Sheet: enough of the SpreadsheetApp surface the bridge uses.
class Sheet {
  constructor(rows=[]){this.cells=rows.map(r=>[...r]);}
  getLastRow(){for(let i=this.cells.length;i>0;i--)if(this.cells[i-1].some(v=>v!==''&&v!=null))return i;return 0;}
  getMaxRows(){return Math.max(this.cells.length,50);}
  getMaxColumns(){return 26;}
  insertRowsAfter(){} insertColumnsAfter(){} setFrozenRows(){} setColumnWidth(){} setColumnWidths(){}
  getRange(r,c=1,nr=1,nc=1){
    if(typeof r==='string'){const m=/^([A-Z])(\d+)$/.exec(r);c=m[1].charCodeAt(0)-64;r=+m[2];}
    const s=this;
    const cell=(i,j)=>{while(s.cells.length<r+i)s.cells.push([]);const row=s.cells[r+i-1];return row[c+j-1]??'';};
    const range={
      getValues:()=>Array.from({length:nr},(_,i)=>Array.from({length:nc},(_,j)=>cell(i,j))),
      setValues:v=>{v.forEach((row,i)=>row.forEach((x,j)=>{cell(i,j);s.cells[r+i-1][c+j-1]=x;}));return range;},
      setValue:x=>range.setValues([[x]]),
      clearContent:()=>range.setValues(Array.from({length:nr},()=>Array(nc).fill(''))),
      setNumberFormat:()=>range,setBackground:()=>range,setFontColor:()=>range,setFontWeight:()=>range
    };
    return range;
  }
}

function harness({tasks=[{id:'task-1',title:'Existing',status:'needsAction'}],lists=[{id:'list',title:'My Tasks'}],createError=false,today='2027-01-01'}={}){
  const calls=[];
  const store=new Map(lists.map(l=>[l.id,new Map()]));
  tasks.forEach(t=>store.get(t.list||'list').set(t.id,{...t}));
  let seq=0;
  const find=(list,id)=>{const t=store.get(list)&&store.get(list).get(id);if(!t)throw Error('Not Found');return t;};
  const Tasks={
    Tasks:{
      get:(list,id)=>{calls.push(['get',list,id]);const t=store.get(list)&&store.get(list).get(id);return t?{...t}:{id:'other'};},
      insert:(body,list,opts)=>{calls.push(['insert',body,list,opts]);if(createError)throw Error('API error');const t={id:'new-'+(++seq),status:'needsAction',...body,...(opts&&opts.parent?{parent:opts.parent}:{})};store.get(list).set(t.id,t);return {...t};},
      patch:(body,list,id)=>{calls.push(['patch',body,list,id]);const t=find(list,id);Object.assign(t,body);return {...t};},
      update:(body,list,id)=>{calls.push(['update',body,list,id]);store.get(list).set(id,{...body});return {...body};},
      remove:(list,id)=>{calls.push(['remove',list,id]);find(list,id).deleted=true;},
      move:(list,id,opts)=>{calls.push(['move',list,id,opts]);const t=find(list,id);if(opts.destinationTasklist){store.get(list).delete(id);store.get(opts.destinationTasklist).set(id,t);}if(opts.parent)t.parent=opts.parent;return {...t};},
      clear:list=>{calls.push(['clear',list]);},
      list:(list,opts)=>{calls.push(['list',list,opts]);return {items:[...store.get(list).values()].filter(t=>(opts.showDeleted||!t.deleted)&&(opts.showCompleted||t.status!=='completed')).map(t=>({...t}))};}
    },
    Tasklists:{
      list:()=>({items:lists.map(l=>({...l}))}),
      insert:body=>{calls.push(['insertList',body]);const l={id:'list-'+(++seq),...body};lists.push(l);store.set(l.id,new Map());return l;},
      patch:(body,id)=>{calls.push(['patchList',body,id]);const l=lists.find(x=>x.id===id);Object.assign(l,body);return {...l};},
      remove:id=>{calls.push(['removeList',id]);}
    }
  };
  const props=new Map();
  const context=vm.createContext({Tasks,Date,Map,Set,Math,Number,String,Object,Array,JSON,console,Infinity,
    Utilities:{formatDate:d=>d.toISOString().slice(0,10),getUuid:()=>'abcdef12-0000'},
    SpreadsheetApp:{flush(){}},
    PropertiesService:{getScriptProperties:()=>({getProperty:k=>props.get(k)??null,setProperty:(k,v)=>props.set(k,v)})}});
  vm.runInContext(code,context);
  const sheets={Tasks:new Sheet([vm.runInContext("TASK_HEADERS",context)]),Repeats:new Sheet([vm.runInContext("REPEAT_HEADERS",context)]),Lists:new Sheet([vm.runInContext("LIST_HEADERS",context)]),Bridge:new Sheet()};
  const ss={getSheetByName:n=>sheets[n]||null,getSpreadsheetTimeZone:()=>'UTC'};
  const ctx={ss,tz:'UTC',defaultList:'list',lists:null,today};
  const run=(action,{id='',title='',due='',notes='',list='',parent='',previous='',repeat=''}={})=>
    context.executeCommand_(['req',action,id,title,due,notes,'PENDING','','',list,parent,previous,repeat],ctx);
  const rules=()=>context.rules_(ctx).map(r=>r.values);
  return {context,run,calls,store,ctx,sheets,rules,lists};
}
const writes=calls=>calls.filter(c=>!['get','list'].includes(c[0]));

test('CREATE date-only writes a real Tasks body and returns task ID',()=>{
  const {run,calls}=harness();const r=run('CREATE',{title:'Temporary task',due:'2027-01-05',notes:'test'});
  assert.equal(r.taskId,'new-1');assert.equal(calls[0][1].due,'2027-01-05T00:00:00.000Z');assert.equal(calls[0][1].notes,'test');
});
test('UPDATE title and date without replacing unrelated fields',()=>{
  const {run,calls}=harness();assert.equal(run('UPDATE',{id:'task-1',title:'New',due:'2027-01-06'}).taskId,'task-1');
  assert.equal(calls[0][0],'patch');assert.equal(calls[0][1].title,'New');assert.equal(calls[0][1].due,'2027-01-06T00:00:00.000Z');assert.equal('notes' in calls[0][1],false);
});
test('UPDATE can clear notes explicitly',()=>{const {run,calls}=harness();run('UPDATE',{id:'task-1',notes:'__CLEAR__'});assert.equal(calls[0][1].notes,'')});
test('UPDATE can clear a due date by sending the task without it',()=>{
  const {run,calls,store}=harness({tasks:[{id:'task-1',title:'Dated',due:'2027-01-05T00:00:00.000Z',status:'needsAction'}]});
  run('UPDATE',{id:'task-1',due:'__CLEAR__'});
  assert.equal(writes(calls)[0][0],'update');assert.equal('due' in store.get('list').get('task-1'),false);
});
test('COMPLETE sets only completed status; UNCOMPLETE reopens',()=>{
  const {run,calls}=harness();run('COMPLETE',{id:'task-1'});deq(calls[0][1],{status:'completed'});
  run('UNCOMPLETE',{id:'task-1'});deq(calls[1][1],{status:'needsAction'});
});
test('DELETE requires an exact existing ID and rejects extra fields',()=>{
  const {run,calls,store}=harness();
  assert.throws(()=>run('DELETE'),/requires a task_id/);
  assert.throws(()=>run('DELETE',{id:'task-1',title:'wrong'}),/must not include title/);
  assert.throws(()=>run('DELETE',{id:'different'}),/not found/);
  assert.equal(calls.filter(c=>c[0]==='remove').length,0);
  assert.equal(run('DELETE',{id:'task-1'}).message,'Deleted in Google Tasks.');
  assert.equal(store.get('list').get('task-1').deleted,true);
});
test('DELETE rejects already deleted and assigned tasks',()=>{
  for(const task of [{id:'task-1',deleted:true},{id:'task-1',assignmentInfo:{}}]){
    const {run,calls}=harness({tasks:[task]});assert.throws(()=>run('DELETE',{id:'task-1'}));
    assert.equal(calls.filter(c=>c[0]==='remove').length,0);
  }
});
test('invalid dates, times, unsupported actions, blank create are rejected without writes',()=>{
  const {run,calls}=harness();
  for(const due of ['2027-02-30','2027-01-05 09:00','2027-13-01'])assert.throws(()=>run('CREATE',{title:'a',due}));
  assert.throws(()=>run('CREATE'),/requires title/);
  assert.throws(()=>run('UPDATE',{id:'task-1'}),/requires title/);
  assert.throws(()=>run('UNKNOWN',{id:'task-1'}),/Unsupported action/);
  assert.throws(()=>run('SYNC',{title:'x'}),/must not include title/);
  assert.throws(()=>run('CREATE',{title:'a',repeat:"hourly"}),/repeat rule/);
  assert.equal(writes(calls).length,0);
});
test('failed API mutations are not reported as successful',()=>{const {run}=harness({createError:true});assert.throws(()=>run('CREATE',{title:'test'}),/API error/)});

test('lists: create, rename, target by title, refuse deleting the default',()=>{
  const {run,calls}=harness({lists:[{id:'list',title:'My Tasks'},{id:'list-w',title:'Work'}]});
  const created=run('CREATE_LIST',{title:'Groceries'});assert.equal(created.listId,'list-1');
  run('CREATE',{title:'Milk',list:'groceries'});assert.equal(calls.find(c=>c[0]==='insert')[2],'list-1');
  run('RENAME_LIST',{list:'Work',title:'Job'});deq(calls.find(c=>c[0]==='patchList').slice(1),[{title:'Job'},'list-w']);
  assert.throws(()=>run('DELETE_LIST',{list:'list'}),/default list/);
  assert.throws(()=>run('DELETE_LIST',{list:'Job'}),/exact list_id/);
  assert.throws(()=>run('CREATE',{title:'x',list:'Nope'}),/List not found/);
  run('DELETE_LIST',{list:'list-w'});assert.ok(calls.some(c=>c[0]==='removeList'&&c[1]==='list-w'));
});
test('subtasks, ordering, moves between lists, and clear completed',()=>{
  const {run,calls}=harness({lists:[{id:'list',title:'My Tasks'},{id:'list-w',title:'Work'}]});
  run('CREATE',{title:'Child',parent:'task-1',previous:'sib'});
  deq(calls.find(c=>c[0]==='insert')[3],{parent:'task-1',previous:'sib'});
  assert.throws(()=>run('MOVE',{id:'task-1'}),/destination/);
  run('MOVE',{id:'task-1',list:'Work'});
  deq(calls.find(c=>c[0]==='move').slice(1),['list','task-1',{destinationTasklist:'list-w'}]);
  run('CLEAR_COMPLETED',{list:'Work'});deq(calls.at(-1),['clear','list-w']);
});

test('repeat rules parse shortcuts and RRULEs and reject what they cannot honor',()=>{
  const {context}=harness();const fmt=s=>context.formatRepeat_(context.parseRepeat_(s));
  assert.equal(fmt('weekdays'),'FREQ=WEEKLY;BYDAY=MO,TU,WE,TH,FR');
  assert.equal(fmt('RRULE:FREQ=WEEKLY;INTERVAL=2;BYDAY=WE,MO'),'FREQ=WEEKLY;INTERVAL=2;BYDAY=MO,WE');
  assert.equal(fmt('freq=monthly;byday=-1fr;count=6'),'FREQ=MONTHLY;BYDAY=-1FR;COUNT=6');
  assert.equal(fmt('FREQ=MONTHLY;BYMONTHDAY=-1;UNTIL=2027-12-31'),'FREQ=MONTHLY;BYMONTHDAY=-1;UNTIL=20271231');
  for(const bad of ['FREQ=HOURLY','FREQ=WEEKLY;BYDAY=XX','FREQ=MONTHLY;BYDAY=MO,TU','FREQ=DAILY;COUNT=2;UNTIL=20270101','FREQ=DAILY;BYHOUR=9','FREQ=WEEKLY;BYMONTHDAY=3'])
    assert.throws(()=>context.parseRepeat_(bad),undefined,bad);
});
test('next occurrence math covers intervals, weekdays, month ends and ordinals',()=>{
  const {context}=harness();
  const next=(rule,anchor,after)=>{const d=context.nextOccurrence_(context.parseRepeat_(rule),context.dayNum_(anchor),context.dayNum_(after));return d==null?null:context.dayStr_(d);};
  assert.equal(next('daily','2027-01-01','2027-01-01'),'2027-01-02');
  assert.equal(next('FREQ=DAILY;INTERVAL=3','2027-01-01','2027-01-02'),'2027-01-04');
  assert.equal(next('weekdays','2027-01-01','2027-01-01'),'2027-01-04');// Fri -> Mon
  assert.equal(next('biweekly','2027-01-04','2027-01-04'),'2027-01-18');
  assert.equal(next('FREQ=WEEKLY;INTERVAL=2;BYDAY=MO,TH','2027-01-04','2027-01-04'),'2027-01-07');
  assert.equal(next('FREQ=WEEKLY;INTERVAL=2;BYDAY=MO,TH','2027-01-04','2027-01-07'),'2027-01-18');
  assert.equal(next('monthly','2027-01-31','2027-01-31'),'2027-02-28');// clamps short months
  assert.equal(next('monthly','2027-01-31','2027-02-28'),'2027-03-31');
  assert.equal(next('FREQ=MONTHLY;BYDAY=2TU','2027-01-12','2027-01-12'),'2027-02-09');
  assert.equal(next('FREQ=MONTHLY;BYDAY=-1FR','2027-01-29','2027-01-29'),'2027-02-26');
  assert.equal(next('FREQ=MONTHLY;INTERVAL=3;BYMONTHDAY=-1','2027-01-31','2027-01-31'),'2027-04-30');
  assert.equal(next('yearly','2028-02-29','2028-02-29'),'2029-02-28');
  assert.equal(next('FREQ=DAILY;UNTIL=20270102','2027-01-01','2027-01-02'),null);
  assert.equal(context.firstDue_(context.parseRepeat_('FREQ=WEEKLY;BYDAY=TU,TH'),'2027-01-04'),'2027-01-05');
});
test('CREATE with repeat stores a rule and snaps the due date onto the schedule',()=>{
  const {run,rules}=harness();
  const r=run('CREATE',{title:'Gym',due:'2027-01-04',repeat:'FREQ=WEEKLY;BYDAY=TU,TH'});
  assert.match(r.message,/repeats FREQ=WEEKLY;BYDAY=TU,TH starting 2027-01-05/);
  const [rule]=rules();assert.equal(rule[1],'new-1');assert.equal(rule[6],'2027-01-05');assert.equal(rule[8],'ACTIVE');
  assert.throws(()=>run('CREATE',{title:'Sub',parent:'task-1',repeat:'daily'}),/Subtasks cannot repeat/);
});
test('COMPLETE on a repeating task creates exactly one next occurrence and moves the rule',()=>{
  const {run,rules,calls,store}=harness();
  run('CREATE',{title:'Water plants',due:'2027-01-03',notes:'balcony',repeat:'FREQ=DAILY;INTERVAL=2'});
  const done=run('COMPLETE',{id:'new-1'});
  assert.match(done.message,/Next occurrence new-2 due 2027-01-05/);
  const next=store.get('list').get('new-2');assert.equal(next.title,'Water plants');assert.equal(next.notes,'balcony');
  assert.equal(rules()[0][1],'new-2');assert.equal(rules()[0][7],'2');
  // Completing an old occurrence again does not spawn another copy.
  run('COMPLETE',{id:'new-1'});assert.equal(calls.filter(c=>c[0]==='insert').length,2);
});
test('late completion skips missed dates; COUNT ends the series',()=>{
  const {run,rules,ctx}=harness();
  run('CREATE',{title:'Daily',due:'2027-01-01',repeat:'FREQ=DAILY;COUNT=2'});
  ctx.today='2027-01-10';
  assert.match(run('COMPLETE',{id:'new-1'}).message,/due 2027-01-11/);
  assert.match(run('COMPLETE',{id:'new-2'}).message,/Repeat ended: Reached its COUNT/);
  assert.equal(rules()[0][8],'ENDED');
});
test('repeats completed or deleted in the Tasks app are picked up on the next poll',()=>{
  const {run,rules,store,context,ctx}=harness();
  run('CREATE',{title:'Weekly review',due:'2027-01-08',repeat:'weekly'});
  run('CREATE',{title:'Other',due:'2027-01-08',repeat:'monthly'});
  assert.equal(context.checkRepeats_(ctx),false);
  store.get('list').get('new-1').status='completed';
  store.get('list').get('new-2').deleted=true;
  assert.equal(context.checkRepeats_(ctx),true);
  const [weekly,monthly]=rules();
  assert.equal(weekly[6],'2027-01-15');assert.equal(weekly[1],'new-3');assert.equal(monthly[8],'STOPPED');
});
test('SKIP, UPDATE repeat changes, and stopping a repeat',()=>{
  const {run,rules,store}=harness({tasks:[{id:'task-1',title:'Rent',due:'2027-01-01T00:00:00.000Z',status:'needsAction'}]});
  assert.throws(()=>run('SKIP',{id:'task-1'}),/only applies to repeating/);
  assert.match(run('UPDATE',{id:'task-1',repeat:'monthly'}).message,/Now repeats FREQ=MONTHLY from 2027-01-01/);
  assert.throws(()=>run('UPDATE',{id:'task-1',due:'__CLEAR__'}),/need a due date/);
  assert.match(run('SKIP',{id:'task-1'}).message,/due 2027-02-01/);
  assert.equal(store.get('list').get('task-1').deleted,true);
  run('UPDATE',{id:'new-1',repeat:'FREQ=MONTHLY;BYDAY=1TU'});
  assert.equal(rules()[0][6],"2027-02-02");assert.equal(store.get("list").get("new-1").due,"2027-02-02T00:00:00.000Z");
  assert.match(run('UPDATE',{id:'new-1',repeat:'__CLEAR__'}).message,/Repeat stopped/);
  assert.equal(rules()[0][8],'STOPPED');
  assert.throws(()=>run('UPDATE',{id:'new-1',repeat:'__CLEAR__'}),/not repeating/);
});
test('MOVE keeps a repeating task tracked in its new list; DELETE stops it',()=>{
  const {run,rules}=harness({lists:[{id:'list',title:'My Tasks'},{id:'list-w',title:'Work'}]});
  run('CREATE',{title:'Standup',due:'2027-01-04',repeat:'weekdays'});
  assert.throws(()=>run('MOVE',{id:'new-1',parent:'task-1'}),/cannot become subtasks/);
  run('MOVE',{id:'new-1',list:'Work'});assert.equal(rules()[0][2],'list-w');
  assert.match(run('DELETE',{id:'new-1'}).message,/Repeat stopped/);assert.equal(rules()[0][8],'STOPPED');
});
test('SYNC snapshots every list, with list, subtask and repeat columns',()=>{
  const {run,sheets,context}=harness({lists:[{id:'list',title:'My Tasks'},{id:'list-w',title:'Work'}],
    tasks:[{id:'task-1',title:'=HACK()',status:'needsAction'},{id:'c',title:'Child',parent:'task-1',list:'list-w',status:'needsAction'}]});
  run('CREATE',{title:'Bins',due:'2027-01-05',repeat:'weekly'});
  run('SYNC');
  const rows=sheets.Tasks.getRange(2,1,3,vm.runInContext("TASK_HEADERS",context).length).getValues();
  assert.equal(rows[0][1],"'=HACK()");
  assert.equal(rows.find(r=>r[0]==='new-1')[10],'FREQ=WEEKLY');
  deq(rows.find(r=>r[0]==='c').slice(5,8),['Work','list-w','task-1']);
  assert.equal(sheets.Lists.getRange(2,1,2,4).getValues()[0][2],'yes');
});
test('v1 sheets migrate by appending columns; mismatched headers are refused',()=>{
  const {context}=harness();
  const v1=new Sheet([['request_id','action','task_id','title','due_date','notes','status','result','processed_utc']]);
  context.prepareSheet_({getSheetByName:()=>v1},'Queue',vm.runInContext("QUEUE_HEADERS",context));
  deq(v1.cells[0].slice(9),['list','parent','previous','repeat']);
  const odd=new Sheet([['request_id','verb']]);
  assert.throws(()=>context.prepareSheet_({getSheetByName:()=>odd},'Queue',vm.runInContext("QUEUE_HEADERS",context)),/unexpected headers/);
});
test('formula-like strings are escaped before writing task snapshots',()=>{const {context}=harness();assert.equal(context.cellText_('=IMPORTXML("x")'),"'=IMPORTXML(\"x\")");assert.equal(context.cellText_('Plain title'),'Plain title')});
test('manifest preserves only the existing Tasks advanced service and V8',()=>{const m=JSON.parse(fs.readFileSync(path.join(__dirname,'../src/appsscript.json'),'utf8'));deq(m.dependencies.enabledAdvancedServices,[{userSymbol:'Tasks',version:'v1',serviceId:'tasks'}]);assert.equal(m.runtimeVersion,'V8')});
test('Deployment fingerprints ignore JSON key order and line ending differences',()=>{
  const d=require('../deploy.cjs');
  const a={'Code.js':'const x = 1;\r\n','appsscript.json':'{"runtimeVersion":"V8","timeZone":"UTC"}'};
  const b={'Code.js':'const x = 1;\n','appsscript.json':'{"timeZone":"UTC","runtimeVersion":"V8"}'};
  assert.equal(d.fingerprint(a),d.fingerprint(b));assert.equal(d.sameManifest(a,b),true);
});
test('Deployment refuses drift unless bound to an explicit reviewed baseline',()=>{
  const {allowedBaseline}=require('../deploy.cjs');
  assert.equal(allowedBaseline('live','target',null,null),false);
  assert.equal(allowedBaseline('target','target',null,null),true);
  assert.equal(allowedBaseline('live','target','live',null),true);
  assert.equal(allowedBaseline('live','target',null,{live:'live',target:'target'}),true);
  assert.equal(allowedBaseline('live','target2',null,{live:'live',target:'target'}),false);
});
test('Deployment refuses extra files or manifest changes',()=>{
  const d=require('../deploy.cjs');const files=d.readSource();
  assert.equal(d.inventory(files),true);
  assert.equal(d.inventory({...files,'Unknown.js':'function x(){}'}),false);
  assert.equal(d.sameManifest(files,{...files,'appsscript.json':'{"runtimeVersion":"V8"}'}),false);
});
test('processQueue migrates a v1 install, runs a repeating CREATE, and refreshes the snapshot',()=>{
  const {context,sheets,rules,store}=harness();
  const v1Queue=new Sheet([['request_id','action','task_id','title','due_date','notes','status','result','processed_utc'],
    ['a','CREATE','','Trash night','2027-01-04','','PENDING','',''],['a2','DONE_ROW','','','','','DONE','','']]);
  // A v1 install has no Lists or Repeats tabs yet.
  delete sheets.Lists;delete sheets.Repeats;
  const all={...sheets,Queue:v1Queue,Bridge:new Sheet()};
  const ss={getSheetByName:n=>all[n]||null,insertSheet:n=>(all[n]=new Sheet()),getSpreadsheetTimeZone:()=>'UTC'};
  vm.runInContext('PropertiesService',context).getScriptProperties().setProperty('TASK_LIST_ID','list');
  Object.assign(vm.runInContext('SpreadsheetApp',context),{getActiveSpreadsheet:()=>ss});
  context.LockService={getScriptLock:()=>({tryLock:()=>true,releaseLock(){}})};
  v1Queue.cells[1][12]='weekly';
  context.processQueue();
  assert.deepEqual(v1Queue.cells[0].slice(9),['list','parent','previous','repeat']);
  assert.equal(v1Queue.cells[1][6],'DONE');assert.equal(v1Queue.cells[1][2],'new-1');
  assert.equal(all.Repeats.cells[1][1],'new-1');assert.equal(all.Bridge.getRange('B3').getValues()[0][0],'READY');
  assert.ok(all.Tasks.cells.some(r=>r[0]==='new-1'&&r[10]==='FREQ=WEEKLY'));
  assert.equal(store.get('list').get('new-1').due,'2027-01-04T00:00:00.000Z');
});
