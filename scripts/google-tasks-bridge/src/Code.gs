/**
 * @OnlyCurrentDoc
 * Google Tasks Bridge v1.1
 * Bound to a new, PRIVATE Google Sheet named Google Tasks Bridge.
 * Enable the Tasks advanced service, then run setupBridge once.
 * No external requests, web deployment, stored tokens, or sharing.
 */
const BRIDGE_VERSION = '1.1.0';
const QUEUE_HEADERS = ['request_id','action','task_id','title','due_date','notes','status','result','processed_utc'];
const TASK_HEADERS = ['task_id','title','due_date','status','updated_utc'];
const STATUS_HEADERS = ['field','value'];
const POLL_MINUTES = 5;
const MAX_BATCH = 20;

function setupBridge() {
  const ss = SpreadsheetApp.getActiveSpreadsheet();
  if (!ss) throw new Error('Open a spreadsheet and create its bound Apps Script project.');
  // Confirm Tasks access before any trigger is installed.
  const list = Tasks.Tasklists.get('@default');
  if (!list || !list.id) throw new Error('Could not resolve your default Google Tasks list.');
  PropertiesService.getScriptProperties().setProperty('TASK_LIST_ID', list.id);
  const queue = prepareSheet_(ss, 'Queue', QUEUE_HEADERS);
  const tasks = prepareSheet_(ss, 'Tasks', TASK_HEADERS);
  const bridge = prepareSheet_(ss, 'Bridge', STATUS_HEADERS);
  queue.setColumnWidths(1, 3, 180);
  queue.setColumnWidth(4, 290);
  queue.setColumnWidth(5, 120);
  queue.setColumnWidth(6, 420);
  queue.setColumnWidth(7, 145);
  queue.setColumnWidth(8, 380);
  queue.setColumnWidth(9, 185);
  tasks.setColumnWidth(1, 220);
  tasks.setColumnWidth(2, 380);
  tasks.setColumnWidth(3, 120);
  tasks.setColumnWidth(4, 145);
  tasks.setColumnWidth(5, 185);
  bridge.setColumnWidth(1, 200);
  bridge.setColumnWidth(2, 430);
  bridge.getRange(2, 1, 7, 2).setValues([
    ['version', BRIDGE_VERSION], ['state', 'SETTING_UP'],
    ['default_list', cellText_(list.title || '')], ['poll_minutes', POLL_MINUTES],
    ['last_poll_utc', ''], ['last_sync_utc', ''], ['last_error', '']
  ]);
  syncTasks_(ss, list.id);
  // Install one trigger, without affecting unrelated triggers in this project.
  const existing = ScriptApp.getProjectTriggers().filter(t => t.getHandlerFunction() === 'processQueue');
  if (!existing.length) ScriptApp.newTrigger('processQueue').timeBased().everyMinutes(POLL_MINUTES).create();
  for (let i = 1; i < existing.length; i++) ScriptApp.deleteTrigger(existing[i]);
  status_(ss, 'READY', '');
  console.log('Bridge ready: ' + ss.getUrl());
}

function prepareSheet_(ss, name, headers) {
  const sheet = ss.getSheetByName(name) || ss.insertSheet(name);
  if (sheet.getLastRow() > 0) {
    const current = sheet.getRange(1, 1, 1, headers.length).getValues()[0];
    if (current.some((value, i) => value !== headers[i])) {
      throw new Error('Existing sheet has unexpected headers: ' + name + '. Use a new private workbook.');
    }
  } else {
    sheet.getRange(1, 1, 1, headers.length).setValues([headers]);
  }
  sheet.setFrozenRows(1);
  sheet.getRange(1,1,1,headers.length).setBackground('#234E59').setFontColor('#FFFFFF').setFontWeight('bold');
  if (sheet.getMaxRows() > 1) sheet.getRange(2,1,sheet.getMaxRows()-1,headers.length).setNumberFormat('@');
  return sheet;
}

function processQueue() {
  const lock = LockService.getScriptLock();
  if (!lock.tryLock(1000)) return;
  let ss;
  try {
    ss = SpreadsheetApp.getActiveSpreadsheet();
    const queue = ss.getSheetByName('Queue');
    const listId = PropertiesService.getScriptProperties().getProperty('TASK_LIST_ID');
    if (!queue || !listId) throw new Error('Run setupBridge first.');
    status_(ss, 'READY', '');
    const last = queue.getLastRow();
    if (last < 2) return;
    const rows = queue.getRange(2, 1, last - 1, QUEUE_HEADERS.length).getValues();
    const counts = new Map();
    rows.forEach(row => { const id = txt_(row[0]); if (id) counts.set(id, (counts.get(id) || 0) + 1); });
    let handled = 0;
    let refresh = false;
    let lastError = '';
    for (let i = 0; i < rows.length && handled < MAX_BATCH; i++) {
      const row = rows[i];
      if (txt_(row[6]).toUpperCase() !== 'PENDING') continue;
      const rowNo = i + 2;
      handled++;
      // Persist a claim before any API mutation. Interrupted or ambiguous writes
      // are never automatically retried; reconcile against Google Tasks first.
      queue.getRange(rowNo, 7, 1, 3).setValues([['PROCESSING', '', new Date().toISOString()]]);
      SpreadsheetApp.flush();
      try {
        const requestId = txt_(row[0]);
        if (!requestId || counts.get(requestId) !== 1) throw new Error('Missing or duplicate request_id.');
        const result = executeCommand_(row, listId, ss.getSpreadsheetTimeZone(), ss);
        if (result.taskId) queue.getRange(rowNo, 3).setValue(cellText_(result.taskId));
        queue.getRange(rowNo, 7, 1, 3).setValues([['DONE', result.message, new Date().toISOString()]]);
        if (txt_(row[1]).toUpperCase() !== 'SYNC') refresh = true;
      } catch (error) {
        lastError = String(error.message || error);
        queue.getRange(rowNo, 7, 1, 3).setValues([['ERROR', cellText_(lastError), new Date().toISOString()]]);
      }
      SpreadsheetApp.flush();
    }
    if (refresh) {
      try { syncTasks_(ss, listId); }
      catch (error) { lastError = 'Task snapshot refresh failed: ' + String(error.message || error); }
    }
    if (lastError) status_(ss, 'CHECK_QUEUE', lastError);
    else if (rows.some(r => ['PROCESSING','ERROR'].includes(txt_(r[6]).toUpperCase()) && txt_(r[6]).toUpperCase() !== 'PENDING')) {
      // Prior unresolved rows may need attention even when no new commands failed.
      status_(ss, 'CHECK_QUEUE', 'Review earlier PROCESSING or ERROR rows; never retry blindly.');
    }
  } catch (error) {
    if (ss && ss.getSheetByName('Bridge')) status_(ss, 'ERROR', String(error.message || error));
    throw error;
  } finally {
    lock.releaseLock();
  }
}

function executeCommand_(row, listId, tz, ss) {
  const action = txt_(row[1]).toUpperCase();
  const taskId = txt_(row[2]);
  const title = txt_(row[3]);
  const due = normalizeDate_(row[4], tz);
  const notes = row[5] == null ? '' : String(row[5]);
  if (title.length > 1024 || notes.length > 8192) throw new Error('Title or notes exceed API limits.');
  if (action === 'SYNC') {
    if (taskId || title || due || notes) throw new Error('SYNC must not include task fields.');
    syncTasks_(ss, listId);
    return {message:'Task snapshot refreshed.'};
  }
  if (action === 'CREATE') {
    if (taskId || !title) throw new Error('CREATE requires title and a blank task_id.');
    const body = {title};
    if (due) body.due = due;
    if (notes) body.notes = notes;
    const task = Tasks.Tasks.insert(body, listId);
    if (!task || !task.id) throw new Error('Create returned no task ID; verify Google Tasks before retrying.');
    return {taskId:task.id, message:'Created in Google Tasks.'};
  }
  if (!['UPDATE','COMPLETE','DELETE'].includes(action)) throw new Error('Unsupported action: ' + action);
  if (!taskId) throw new Error(action + ' requires a task_id from the Tasks tab or an earlier command.');
  if (action === 'DELETE') {
    if (title || due || notes) throw new Error('DELETE must not include replacement fields.');
    const current = Tasks.Tasks.get(listId, taskId);
    if (!current || current.id !== taskId || current.deleted) throw new Error('Task not found or already deleted.');
    if (current.assignmentInfo) throw new Error('Assigned tasks must be deleted at their source.');
    Tasks.Tasks.remove(listId, taskId);
    return {taskId, message:'Deleted in Google Tasks.'};
  }
  if (action === 'COMPLETE') {
    if (title || due || notes) throw new Error('COMPLETE must not include replacement fields.');
    const task = Tasks.Tasks.patch({status:'completed'}, listId, taskId);
    if (!task || task.status !== 'completed') throw new Error('Completion not confirmed; verify before retrying.');
    return {taskId, message:'Completed in Google Tasks.'};
  }
  const patch = {};
  if (title) patch.title = title;
  if (due) patch.due = due;
  if (notes) patch.notes = notes === '__CLEAR__' ? '' : notes;
  if (!Object.keys(patch).length) throw new Error('UPDATE requires title, due_date, or notes.');
  const task = Tasks.Tasks.patch(patch, listId, taskId);
  if (!task || task.id !== taskId) throw new Error('Update not confirmed; verify before retrying.');
  return {taskId, message:'Updated in Google Tasks.'};
}

function syncTasks_(ss, listId) {
  const sheet = ss.getSheetByName('Tasks');
  const rows = [];
  let token;
  do {
    const options = {maxResults:100, showCompleted:false, showHidden:false, showDeleted:false};
    if (token) options.pageToken = token;
    const page = Tasks.Tasks.list(listId, options);
    (page.items || []).forEach(task => rows.push([
      task.id, task.title || '', (task.due || '').slice(0,10), task.status || '', task.updated || ''
    ].map(cellText_)));
    token = page.nextPageToken;
  } while (token);
  // Fetch first; keep the older snapshot if the API request fails.
  if (rows.length + 1 > sheet.getMaxRows()) sheet.insertRowsAfter(sheet.getMaxRows(), rows.length + 1 - sheet.getMaxRows());
  const last = sheet.getLastRow();
  if (rows.length) sheet.getRange(2,1,rows.length,TASK_HEADERS.length).setNumberFormat('@').setValues(rows);
  if (last > rows.length + 1) sheet.getRange(rows.length+2,1,last-rows.length-1,TASK_HEADERS.length).clearContent();
  ss.getSheetByName('Bridge').getRange('B7').setValue(new Date().toISOString());
}

function status_(ss, state, error) {
  const bridge = ss.getSheetByName('Bridge');
  bridge.getRange('B3').setValue(state);
  bridge.getRange('B6').setValue(new Date().toISOString());
  bridge.getRange('B8').setValue(cellText_(error || ''));
}

function normalizeDate_(value, timezone) {
  if (value == null || value === '') return '';
  const date = value instanceof Date ? Utilities.formatDate(value, timezone, 'yyyy-MM-dd') : txt_(value);
  if (!/^\d{4}-\d{2}-\d{2}$/.test(date)) throw new Error('due_date must be YYYY-MM-DD (time is not supported).');
  const stamp = date + 'T00:00:00.000Z';
  const parsed = new Date(stamp);
  if (isNaN(parsed.getTime()) || parsed.toISOString() !== stamp) throw new Error('Invalid due_date: ' + date);
  return stamp;
}
function txt_(value) { return value == null ? '' : String(value).trim(); }
// Prevent an imported task title, error or identifier from becoming a formula.
function cellText_(value) {
  const s = String(value == null ? '' : value);
  return /^[\s]*=/.test(s) ? "'" + s : s;
}

function stopBridge() {
  ScriptApp.getProjectTriggers().filter(t => t.getHandlerFunction() === 'processQueue')
    .forEach(t => ScriptApp.deleteTrigger(t));
  const ss = SpreadsheetApp.getActiveSpreadsheet();
  if (ss && ss.getSheetByName('Bridge')) status_(ss, 'STOPPED', '');
}
