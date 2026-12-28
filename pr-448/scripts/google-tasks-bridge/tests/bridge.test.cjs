const {test}=require('node:test');
const assert=require('node:assert/strict');
const vm=require('node:vm');
const fs=require('node:fs');
const path=require('node:path');
const code=fs.readFileSync(path.join(__dirname,'../src/Code.gs'),'utf8');
function harness({task={id:'task-1',title:'Existing',status:'needsAction'},createError=false}={}) {
  const calls=[];
  const state={...task};
  const Tasks={Tasks:{
    get:(list,id)=>{calls.push(['get',list,id]);return {...state}},
    insert:(body,list)=>{calls.push(['insert',body,list]);if(createError)throw Error('API error');return {id:'new-id',...body}},
    patch:(body,list,id)=>{calls.push(['patch',body,list,id]);return {...state,...body,id}},
    remove:(list,id)=>{calls.push(['remove',list,id]);state.deleted=true}
  }};
  const context=vm.createContext({Tasks,Date,Map,console,Utilities:{formatDate:d=>d.toISOString().slice(0,10)}});
  vm.runInContext(code,context);
  const run=(action,{id='',title='',due='',notes=''}={})=>context.executeCommand_(['req',action,id,title,due,notes,'PENDING','',''],'list','UTC',{});
  return {context,run,calls,state};
}
test('CREATE date-only writes a real Tasks body and returns task ID',()=>{
  const {run,calls}=harness();const r=run('CREATE',{title:'Temporary task',due:'2027-01-05',notes:'test'});
  assert.equal(r.taskId,'new-id');assert.equal(calls[0][1].due,'2027-01-05T00:00:00.000Z');assert.equal(calls[0][1].notes,'test');
});
test('UPDATE title and date without replacing unrelated fields',()=>{
  const {run,calls}=harness();assert.equal(run('UPDATE',{id:'task-1',title:'New',due:'2027-01-06'}).taskId,'task-1');
  assert.equal(calls[0][0],'patch');assert.equal(calls[0][1].title,'New');assert.equal(calls[0][1].due,'2027-01-06T00:00:00.000Z');assert.equal('notes' in calls[0][1],false);
});
test('UPDATE can clear notes explicitly',()=>{const {run,calls}=harness();run('UPDATE',{id:'task-1',notes:'__CLEAR__'});assert.equal(calls[0][1].notes,'')});
test('COMPLETE sets only completed status',()=>{const {run,calls}=harness();run('COMPLETE',{id:'task-1'});assert.equal(calls[0][1].status,'completed')});
test('DELETE requires an exact existing ID and rejects replacement fields',()=>{
  const {run,calls,state}=harness();
  assert.throws(()=>run('DELETE'),/requires a task_id/);
  assert.throws(()=>run('DELETE',{id:'task-1',title:'wrong'}),/replacement fields/);
  assert.throws(()=>run('DELETE',{id:'different'}),/not found/);
  assert.equal(calls.filter(c=>c[0]==='remove').length,0);
  assert.equal(run('DELETE',{id:'task-1'}).message,'Deleted in Google Tasks.');
  assert.equal(state.deleted,true);
});
test('DELETE rejects already deleted and assigned tasks',()=>{
  for(const task of [{id:'task-1',deleted:true},{id:'task-1',assignmentInfo:{}}]){
    const {run,calls}=harness({task});assert.throws(()=>run('DELETE',{id:'task-1'}));
    assert.equal(calls.filter(c=>c[0]==='remove').length,0);
  }
});
test('invalid dates, times, unsupported actions, blank create are rejected without writes',()=>{
  const {run,calls}=harness();
  for(const due of ['2027-02-30','2027-01-05 09:00','2027-13-01'])assert.throws(()=>run('CREATE',{title:'a',due}));
  assert.throws(()=>run('CREATE'),/requires title/);
  assert.throws(()=>run('UPDATE',{id:'task-1'}),/requires title/);
  assert.throws(()=>run('UNKNOWN'),/Unsupported action/);
  assert.equal(calls.length,0);
});
test('failed API mutations are not reported as successful',()=>{const {run}=harness({createError:true});assert.throws(()=>run('CREATE',{title:'test'}),/API error/)});
test('formula-like strings are escaped before writing task snapshots',()=>{const {context}=harness();assert.equal(context.cellText_('=IMPORTXML("x")'),"'=IMPORTXML(\"x\")");assert.equal(context.cellText_('Plain title'),'Plain title')});
test('manifest preserves only the existing Tasks advanced service and V8',()=>{const m=JSON.parse(fs.readFileSync(path.join(__dirname,'../src/appsscript.json'),'utf8'));assert.deepEqual(m.dependencies.enabledAdvancedServices,[{userSymbol:'Tasks',version:'v1',serviceId:'tasks'}]);assert.equal(m.runtimeVersion,'V8')});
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
