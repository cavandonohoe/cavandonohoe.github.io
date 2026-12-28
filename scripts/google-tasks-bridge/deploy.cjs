'use strict';
// A source-only, guarded Apps Script deployment. No live task data is read.
const fs = require('node:fs');
const os = require('node:os');
const path = require('node:path');
const crypto = require('node:crypto');
const vm = require('node:vm');
const { execFileSync } = require('node:child_process');
const ROOT = path.resolve(__dirname, '../..');
const SUBDIR = 'scripts/google-tasks-bridge';
const EXPECTED = ['Code.js', 'appsscript.json'];
const check = (ok, message) => { if (!ok) throw new Error(message); };
const tidy = text => text.replace(/\r\n/g, '\n').replace(/\n*$/, '\n');
function stable(value) {
  if (Array.isArray(value)) return value.map(stable);
  if (value !== null && typeof value === 'object')
    return Object.fromEntries(Object.keys(value).sort().map(k => [k, stable(value[k])]));
  return value;
}
function fingerprint(files) {
  const items = Object.keys(files).sort().map(name => [name, name === 'appsscript.json'
    ? JSON.stringify(stable(JSON.parse(files[name]))) : tidy(files[name])]);
  return crypto.createHash('sha256').update(JSON.stringify(items)).digest('hex');
}
function inventory(files) {
  return JSON.stringify(Object.keys(files).sort()) === JSON.stringify(EXPECTED);
}
function validate(files) {
  check(inventory(files), 'Unexpected remote file inventory');
  new vm.Script(files['Code.js'], {filename: 'Code.js'});
  const manifest = JSON.parse(files['appsscript.json']);
  check(manifest.runtimeVersion === 'V8', 'Unexpected runtime');
}
function readSource(ref) {
  function read(filename) {
    if (!ref) return fs.readFileSync(path.join(__dirname, 'src', filename), 'utf8');
    check(/^[a-f0-9]{40}$/.test(ref), 'Expected a full previous commit SHA');
    return execFileSync('git', ['show', ref+':'+SUBDIR+'/src/'+filename], {
      cwd: ROOT, encoding: 'utf8', stdio: ['ignore','pipe','pipe']
    });
  }
  const files = {'Code.js': read('Code.gs'), 'appsscript.json': read('appsscript.json')};
  validate(files);
  return files;
}
function snapshot(dir) {
  const files = {};
  for (const entry of fs.readdirSync(dir,{withFileTypes:true})) {
    if (['.clasp.json','.claspignore'].includes(entry.name)) continue;
    check(entry.isFile() && !entry.isSymbolicLink(), 'Unexpected remote file type');
    const name = entry.name.replace(/\.gs$/, '.js');
    check(EXPECTED.includes(name) && !Object.hasOwn(files,name), 'Unexpected or duplicate remote filename');
    files[name] = fs.readFileSync(path.join(dir,entry.name),'utf8');
  }
  validate(files);
  return files;
}
function allowedBaseline(live,target,previous,bootstrap) {
  return live === target || (!!previous && live === previous)
    || (!!bootstrap && live === bootstrap.live && target === bootstrap.target);
}
function sameManifest(a,b) {
  return JSON.stringify(stable(JSON.parse(a['appsscript.json']))) ===
    JSON.stringify(stable(JSON.parse(b['appsscript.json'])));
}
function clasp(dir,args) {
  if (args[0] === 'pull') {
    fs.rmSync(path.join(dir,'src'),{recursive:true,force:true});
    fs.mkdirSync(path.join(dir,'src'),{mode:0o700});
  }
  try {
    execFileSync('clasp',['--auth',path.join(dir,'.clasprc.json'),...args],{
      cwd:dir,stdio:['ignore','pipe','pipe'],timeout:120000
    });
  } catch { throw new Error('Clasp operation failed; private details suppressed'); }
}
function prepare(dir,id,auth) {
  fs.mkdirSync(dir,{mode:0o700});
  fs.mkdirSync(path.join(dir,'src'),{mode:0o700});
  fs.writeFileSync(path.join(dir,'.clasp.json'),JSON.stringify({scriptId:id,rootDir:'src'}),{mode:0o600});
  fs.writeFileSync(path.join(dir,'.clasprc.json'),JSON.stringify(auth),{mode:0o600});
}
function deploy() {
  check(process.env.GITHUB_ACTIONS === 'true' && process.env.GITHUB_EVENT_NAME === 'workflow_dispatch' &&
    process.env.GITHUB_REF === 'refs/heads/main','Only manual main deployment is allowed');
  check(process.env.GOOGLE_TASKS_DEPLOY_ENABLED === 'true','Deployment is disabled');
  const id=process.env.GOOGLE_TASKS_SCRIPT_ID || '';
  check(/^[a-zA-Z0-9_-]{20,}$/.test(id),'Missing valid script ID');
  const auth=JSON.parse(process.env.GOOGLE_TASKS_CLASPRC_JSON || 'null');
  check(auth && typeof auth === 'object' && !Array.isArray(auth),'Missing credentials');
  const desired=readSource();
  const targetHash=fingerprint(desired);
  const previousRef=process.env.PREVIOUS_DEPLOYED_COMMIT || '';
  let previous;
  if(previousRef) {
    check(/^[a-f0-9]{40}$/.test(previousRef),'Previous commit must be full SHA');
    execFileSync('git',['merge-base','--is-ancestor',previousRef,'HEAD'],{cwd:ROOT,stdio:'ignore'});
    previous=fingerprint(readSource(previousRef));
  }
  const bootstrap=process.env.GOOGLE_TASKS_BOOTSTRAP_JSON
    ? JSON.parse(process.env.GOOGLE_TASKS_BOOTSTRAP_JSON) : null;
  const temp=fs.mkdtempSync(path.join(os.tmpdir(),'google-tasks-clasp-'));
  fs.chmodSync(temp,0o700);
  try {
    const liveDir=path.join(temp,'live'),pushDir=path.join(temp,'push');
    prepare(liveDir,id,auth); prepare(pushDir,id,auth);
    clasp(liveDir,['pull']);
    const live=snapshot(path.join(liveDir,'src'));
    const liveHash=fingerprint(live);
    check(sameManifest(live,desired),'Manifest drift; review before changing permissions');
    check(allowedBaseline(liveHash,targetHash,previous,bootstrap),'Unverified live source drift; no push');
    if(liveHash===targetHash){console.log('Live source already matches reviewed source. No push needed.');return;}
    for(const [name,source] of Object.entries(desired))
      fs.writeFileSync(path.join(pushDir,'src',name),source,{mode:0o600});
    fs.writeFileSync(path.join(pushDir,'.claspignore'),'**/**\n!Code.js\n!appsscript.json\n');
    clasp(liveDir,['pull']);
    check(fingerprint(snapshot(path.join(liveDir,'src')))===liveHash,'Live source changed during preflight');
    clasp(pushDir,['push','--force']);
    clasp(liveDir,['pull']);
    check(fingerprint(snapshot(path.join(liveDir,'src')))===targetHash,'Source readback did not match');
    console.log('Existing Apps Script HEAD updated and verified. No functions executed.');
  } finally {fs.rmSync(temp,{recursive:true,force:true});}
}
module.exports={fingerprint,inventory,validate,readSource,snapshot,allowedBaseline,sameManifest};
if(require.main===module)try {
  if(process.argv[2]==='fingerprint')console.log(fingerprint(process.argv[3]?snapshot(path.resolve(process.argv[3])):readSource()));
  else if(process.argv[2]==='deploy')deploy();
  else throw new Error('Unsupported command');
} catch {
  console.error('Google Tasks deployment operation refused or failed. No private diagnostics are logged. Consult the bridge README.');
  process.exitCode=1;
}
