/**
 * @OnlyCurrentDoc
 * Google Tasks Bridge v2.0
 * Bound to a new, PRIVATE Google Sheet named Google Tasks Bridge.
 * Enable the Tasks advanced service, then run setupBridge once.
 * No external requests, web deployment, stored tokens, or sharing.
 */
const BRIDGE_VERSION = '2.0.0';
// New columns are only ever appended, so v1 sheets migrate in place.
const QUEUE_HEADERS = ['request_id','action','task_id','title','due_date','notes','status','result',
  'processed_utc','list','parent','previous','repeat'];
const TASK_HEADERS = ['task_id','title','due_date','status','updated_utc','list','list_id','parent',
  'position','notes','repeat','link'];
const LIST_HEADERS = ['list_id','title','default','updated_utc'];
const REPEAT_HEADERS = ['rule_id','task_id','list_id','title','rule','anchor_date','current_due',
  'occurrences','state','changed_utc','note'];
const STATUS_HEADERS = ['field','value'];
const Q = {id:0, action:1, task:2, title:3, due:4, notes:5, status:6, result:7, processed:8,
  list:9, parent:10, previous:11, repeat:12};
const R = {id:0, task:1, list:2, title:3, rule:4, anchor:5, due:6, count:7, state:8, changed:9, note:10};
const FIELD_COLUMNS = {task:'task_id', title:'title', due:'due_date', notes:'notes', list:'list',
  parent:'parent', previous:'previous', repeat:'repeat'};
const CLEAR = '__CLEAR__';
const POLL_MINUTES = 5;
const MAX_BATCH = 20;
const DAY_MS = 86400000;
const WEEKDAYS = ['SU','MO','TU','WE','TH','FR','SA'];
const REPEAT_SHORTCUTS = {
  DAILY:'FREQ=DAILY', WEEKDAYS:'FREQ=WEEKLY;BYDAY=MO,TU,WE,TH,FR', WEEKLY:'FREQ=WEEKLY',
  BIWEEKLY:'FREQ=WEEKLY;INTERVAL=2', MONTHLY:'FREQ=MONTHLY', YEARLY:'FREQ=YEARLY',
  ANNUALLY:'FREQ=YEARLY'
};

function setupBridge() {
  const ss = SpreadsheetApp.getActiveSpreadsheet();
  if (!ss) throw new Error('Open a spreadsheet and create its bound Apps Script project.');
  // Confirm Tasks access before any trigger is installed.
  const list = Tasks.Tasklists.get('@default');
  if (!list || !list.id) throw new Error('Could not resolve your default Google Tasks list.');
  const props = PropertiesService.getScriptProperties();
  props.setProperty('TASK_LIST_ID', list.id);
  const queue = prepareSheet_(ss, 'Queue', QUEUE_HEADERS);
  const tasks = prepareSheet_(ss, 'Tasks', TASK_HEADERS);
  const lists = prepareSheet_(ss, 'Lists', LIST_HEADERS);
  const repeats = prepareSheet_(ss, 'Repeats', REPEAT_HEADERS);
  const bridge = prepareSheet_(ss, 'Bridge', STATUS_HEADERS);
  [180,180,180,290,120,420,145,380,185,180,180,180,260]
    .forEach((w, i) => queue.setColumnWidth(i + 1, w));
  [220,380,120,145,185,180,220,220,160,380,260,300]
    .forEach((w, i) => tasks.setColumnWidth(i + 1, w));
  [220,300,90,185].forEach((w, i) => lists.setColumnWidth(i + 1, w));
  [120,220,220,300,320,120,120,110,120,185,380].forEach((w, i) => repeats.setColumnWidth(i + 1, w));
  bridge.setColumnWidth(1, 200);
  bridge.setColumnWidth(2, 430);
  bridge.getRange(2, 1, 7, 2).setValues([
    ['version', BRIDGE_VERSION], ['state', 'SETTING_UP'],
    ['default_list', cellText_(list.title || '')], ['poll_minutes', POLL_MINUTES],
    ['last_poll_utc', ''], ['last_sync_utc', ''], ['last_error', '']
  ]);
  props.setProperty('SCHEMA_VERSION', BRIDGE_VERSION);
  syncTasks_(context_(ss, list.id));
  // Install one trigger, without affecting unrelated triggers in this project.
  const existing = ScriptApp.getProjectTriggers()
    .filter(t => t.getHandlerFunction() === 'processQueue');
  if (!existing.length) {
    ScriptApp.newTrigger('processQueue').timeBased().everyMinutes(POLL_MINUTES).create();
  }
  for (let i = 1; i < existing.length; i++) ScriptApp.deleteTrigger(existing[i]);
  status_(ss, 'READY', '');
  console.log('Bridge ready: ' + ss.getUrl());
}

function prepareSheet_(ss, name, headers) {
  const sheet = ss.getSheetByName(name) || ss.insertSheet(name);
  if (sheet.getMaxColumns() < headers.length) {
    sheet.insertColumnsAfter(sheet.getMaxColumns(), headers.length - sheet.getMaxColumns());
  }
  if (sheet.getLastRow() > 0) {
    // Accept an older header row that is an exact prefix, then append the new columns.
    const current = sheet.getRange(1, 1, 1, headers.length).getValues()[0].map(txt_);
    const used = current.filter(Boolean).length;
    if (current.some((value, i) => i < used ? value !== headers[i] : value !== '')) {
      throw new Error('Existing sheet has unexpected headers: ' + name +
        '. Use a new private workbook.');
    }
  }
  sheet.getRange(1, 1, 1, headers.length).setValues([headers]);
  sheet.setFrozenRows(1);
  sheet.getRange(1, 1, 1, headers.length)
    .setBackground('#234E59').setFontColor('#FFFFFF').setFontWeight('bold');
  if (sheet.getMaxRows() > 1) {
    sheet.getRange(2, 1, sheet.getMaxRows() - 1, headers.length).setNumberFormat('@');
  }
  return sheet;
}

// Migrates a live v1 install on its next poll; no reinstall or trigger change needed.
function ensureSchema_(ss) {
  const props = PropertiesService.getScriptProperties();
  if (props.getProperty('SCHEMA_VERSION') === BRIDGE_VERSION) return;
  prepareSheet_(ss, 'Queue', QUEUE_HEADERS);
  prepareSheet_(ss, 'Tasks', TASK_HEADERS);
  prepareSheet_(ss, 'Lists', LIST_HEADERS);
  prepareSheet_(ss, 'Repeats', REPEAT_HEADERS);
  ss.getSheetByName('Bridge').getRange('B2').setValue(BRIDGE_VERSION);
  props.setProperty('SCHEMA_VERSION', BRIDGE_VERSION);
}

function context_(ss, defaultList) {
  return {ss, tz: ss.getSpreadsheetTimeZone(), defaultList, lists: null, today: ''};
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
    ensureSchema_(ss);
    status_(ss, 'READY', '');
    const ctx = context_(ss, listId);
    const last = queue.getLastRow();
    const rows = last < 2 ? [] : queue.getRange(2, 1, last - 1, QUEUE_HEADERS.length).getValues();
    const counts = new Map();
    rows.forEach(row => {
      const id = txt_(row[Q.id]);
      if (id) counts.set(id, (counts.get(id) || 0) + 1);
    });
    let handled = 0;
    let refresh = false;
    let lastError = '';
    for (let i = 0; i < rows.length && handled < MAX_BATCH; i++) {
      const row = rows[i];
      if (txt_(row[Q.status]).toUpperCase() !== 'PENDING') continue;
      const rowNo = i + 2;
      handled++;
      // Persist a claim before any API mutation. Interrupted or ambiguous writes
      // are never automatically retried; reconcile against Google Tasks first.
      queue.getRange(rowNo, Q.status + 1, 1, 3)
        .setValues([['PROCESSING', '', new Date().toISOString()]]);
      SpreadsheetApp.flush();
      try {
        const requestId = txt_(row[Q.id]);
        if (!requestId || counts.get(requestId) !== 1) throw new Error('Missing or duplicate request_id.');
        const result = executeCommand_(row, ctx);
        if (result.taskId) queue.getRange(rowNo, Q.task + 1).setValue(cellText_(result.taskId));
        if (result.listId) queue.getRange(rowNo, Q.list + 1).setValue(cellText_(result.listId));
        queue.getRange(rowNo, Q.status + 1, 1, 3)
          .setValues([['DONE', cellText_(result.message), new Date().toISOString()]]);
        if (txt_(row[Q.action]).toUpperCase() !== 'SYNC') refresh = true;
      } catch (error) {
        lastError = String(error.message || error);
        queue.getRange(rowNo, Q.status + 1, 1, 3)
          .setValues([['ERROR', cellText_(lastError), new Date().toISOString()]]);
      }
      SpreadsheetApp.flush();
    }
    // Pick up repeating tasks completed or deleted directly in Google Tasks.
    try {
      if (checkRepeats_(ctx)) refresh = true;
    } catch (error) {
      lastError = 'Repeat check failed: ' + String(error.message || error);
    }
    if (refresh) {
      try { syncTasks_(ctx); }
      catch (error) { lastError = 'Task snapshot refresh failed: ' + String(error.message || error); }
    }
    if (lastError) {
      status_(ss, 'CHECK_QUEUE', lastError);
    } else if (rows.some(r => ['PROCESSING','ERROR'].includes(txt_(r[Q.status]).toUpperCase()))) {
      // Prior unresolved rows may need attention even when no new commands failed.
      status_(ss, 'CHECK_QUEUE', 'Review earlier PROCESSING or ERROR rows; never retry blindly.');
    } else if (rules_(ctx).some(r => r.values[R.state] === 'GENERATING')) {
      status_(ss, 'CHECK_REPEATS', 'A repeat rule is stuck in GENERATING. Check Google Tasks for ' +
        'its next occurrence, then set task_id, current_due and state ACTIVE by hand.');
    }
  } catch (error) {
    if (ss && ss.getSheetByName('Bridge')) status_(ss, 'ERROR', String(error.message || error));
    throw error;
  } finally {
    lock.releaseLock();
  }
}

function executeCommand_(row, ctx) {
  const action = txt_(row[Q.action]).toUpperCase();
  const f = {
    task: txt_(row[Q.task]), title: txt_(row[Q.title]), due: txt_(row[Q.due]),
    notes: row[Q.notes] == null ? '' : String(row[Q.notes]), list: txt_(row[Q.list]),
    parent: txt_(row[Q.parent]), previous: txt_(row[Q.previous]), repeat: txt_(row[Q.repeat])
  };
  if (f.title.length > 1024 || f.notes.length > 8192) throw new Error('Title or notes exceed API limits.');
  const dueClear = f.due.toUpperCase() === CLEAR;
  const due = dueClear ? '' : normalizeDate_(row[Q.due], ctx.tz).slice(0, 10);
  const repeatClear = f.repeat.toUpperCase() === CLEAR;
  const repeat = f.repeat && !repeatClear ? parseRepeat_(f.repeat) : null;
  const only = allowed => {
    const extra = Object.keys(FIELD_COLUMNS).filter(k => f[k] && !allowed.includes(k));
    if (extra.length) {
      throw new Error(action + ' must not include ' + extra.map(k => FIELD_COLUMNS[k]).join(', ') + '.');
    }
  };
  const needTask = () => {
    if (!f.task) throw new Error(action + ' requires a task_id from the Tasks tab or an earlier command.');
  };

  if (action === 'SYNC') {
    only([]);
    syncTasks_(ctx);
    return {message:'Task snapshot refreshed.'};
  }

  if (action === 'CREATE') {
    only(['title','due','notes','list','parent','previous','repeat']);
    if (f.task || !f.title) throw new Error('CREATE requires title and a blank task_id.');
    if (dueClear || repeatClear) throw new Error('CREATE does not accept ' + CLEAR + '.');
    if (repeat && f.parent) throw new Error('Subtasks cannot repeat.');
    const listId = resolveList_(ctx, f.list);
    let dueDate = due;
    if (repeat) dueDate = firstDue_(repeat, due || today_(ctx));
    const body = {title: f.title};
    if (dueDate) body.due = dueDate + 'T00:00:00.000Z';
    if (f.notes) body.notes = f.notes;
    const opts = {};
    if (f.parent) opts.parent = f.parent;
    if (f.previous) opts.previous = f.previous;
    const task = Object.keys(opts).length
      ? Tasks.Tasks.insert(body, listId, opts) : Tasks.Tasks.insert(body, listId);
    if (!task || !task.id) throw new Error('Create returned no task ID; verify Google Tasks before retrying.');
    if (!repeat) return {taskId:task.id, message:'Created in Google Tasks.'};
    try {
      addRule_(ctx, task.id, listId, f.title, repeat, dueDate);
    } catch (error) {
      throw new Error('Created task ' + task.id + ' but could not save its repeat rule: ' +
        String(error.message || error));
    }
    return {taskId:task.id, message:'Created in Google Tasks; repeats ' + formatRepeat_(repeat) +
      ' starting ' + dueDate + '.'};
  }

  if (action === 'CREATE_LIST') {
    only(['title']);
    if (!f.title) throw new Error('CREATE_LIST requires title.');
    const list = Tasks.Tasklists.insert({title: f.title});
    if (!list || !list.id) throw new Error('Create list returned no ID; verify before retrying.');
    ctx.lists = null;
    return {listId:list.id, message:'Created task list.'};
  }

  if (action === 'RENAME_LIST') {
    only(['list','title']);
    if (!f.list || !f.title) throw new Error('RENAME_LIST requires list and title.');
    const listId = resolveList_(ctx, f.list);
    const list = Tasks.Tasklists.patch({title: f.title}, listId);
    if (!list || list.id !== listId) throw new Error('Rename not confirmed; verify before retrying.');
    ctx.lists = null;
    return {listId, message:'Renamed task list.'};
  }

  if (action === 'DELETE_LIST') {
    only(['list']);
    if (!f.list) throw new Error('DELETE_LIST requires the exact list_id.');
    const listId = resolveList_(ctx, f.list, true);
    if (listId === ctx.defaultList) throw new Error('The default list cannot be deleted.');
    Tasks.Tasklists.remove(listId);
    ctx.lists = null;
    rules_(ctx).filter(r => r.values[R.list] === listId && isLive_(r))
      .forEach(r => endRule_(r, 'STOPPED', 'List deleted.'));
    return {listId, message:'Deleted task list and every task in it.'};
  }

  if (action === 'CLEAR_COMPLETED') {
    only(['list']);
    const listId = resolveList_(ctx, f.list);
    Tasks.Tasks.clear(listId);
    return {listId, message:'Completed tasks cleared (hidden) from the list.'};
  }

  const known = ['UPDATE','COMPLETE','UNCOMPLETE','SKIP','DELETE','MOVE'];
  if (!known.includes(action)) throw new Error('Unsupported action: ' + action);
  needTask();
  const rule = findRule_(ctx, f.task);

  if (action === 'MOVE') {
    // For MOVE, list is the destination; the source comes from the snapshot or repeat rule.
    only(['task','list','parent','previous']);
    if (!f.list && !f.parent && !f.previous) {
      throw new Error('MOVE requires a destination list, parent, or previous task.');
    }
    if (rule && f.parent) throw new Error('Repeating tasks cannot become subtasks.');
    const source = listForTask_(ctx, f.task, rule);
    const dest = f.list ? resolveList_(ctx, f.list) : source;
    const opts = {};
    if (f.parent) opts.parent = f.parent;
    if (f.previous) opts.previous = f.previous;
    if (dest !== source) opts.destinationTasklist = dest;
    const task = Tasks.Tasks.move(source, f.task, opts);
    if (!task || !task.id) throw new Error('Move not confirmed; verify before retrying.');
    if (rule) {
      rule.values[R.task] = task.id;
      rule.values[R.list] = dest;
      writeRule_(rule);
    }
    return {taskId:task.id, message:'Moved in Google Tasks.'};
  }

  const listId = f.list ? resolveList_(ctx, f.list) : listForTask_(ctx, f.task, rule);

  if (action === 'DELETE') {
    only(['task','list']);
    const current = Tasks.Tasks.get(listId, f.task);
    if (!current || current.id !== f.task || current.deleted) {
      throw new Error('Task not found or already deleted.');
    }
    if (current.assignmentInfo) throw new Error('Assigned tasks must be deleted at their source.');
    Tasks.Tasks.remove(listId, f.task);
    if (rule) endRule_(rule, 'STOPPED', 'Deleted with its task.');
    return {taskId:f.task, message:'Deleted in Google Tasks.' + (rule ? ' Repeat stopped.' : '')};
  }

  if (action === 'COMPLETE') {
    only(['task','list']);
    const task = Tasks.Tasks.patch({status:'completed'}, listId, f.task);
    if (!task || task.status !== 'completed') {
      throw new Error('Completion not confirmed; verify before retrying.');
    }
    if (!rule) return {taskId:f.task, message:'Completed in Google Tasks.'};
    try {
      return {taskId:f.task, message:'Completed in Google Tasks. ' +
        advanceMessage_(advanceRule_(ctx, rule, task))};
    } catch (error) {
      throw new Error('Completed, but the next occurrence failed: ' + String(error.message || error));
    }
  }

  if (action === 'UNCOMPLETE') {
    only(['task','list']);
    const task = Tasks.Tasks.patch({status:'needsAction'}, listId, f.task);
    if (!task || task.status !== 'needsAction') throw new Error('Reopen not confirmed; verify before retrying.');
    return {taskId:f.task, message:'Marked not completed in Google Tasks.'};
  }

  if (action === 'SKIP') {
    // Skip this occurrence only: create the next one, then delete this one.
    only(['task','list']);
    if (!rule) throw new Error('SKIP only applies to repeating tasks.');
    const current = Tasks.Tasks.get(listId, f.task);
    if (!current || current.id !== f.task || current.deleted) throw new Error('Task not found.');
    const next = advanceRule_(ctx, rule, current);
    Tasks.Tasks.remove(listId, f.task);
    return {taskId:f.task, message:'Skipped. ' + advanceMessage_(next)};
  }

  // UPDATE
  only(['task','title','due','notes','list','repeat']);
  if (!f.title && !f.due && !f.notes && !f.repeat) {
    throw new Error('UPDATE requires title, due_date, notes, or repeat.');
  }
  if (repeatClear && !rule) throw new Error('Task is not repeating.');
  if (dueClear && (repeat || (rule && !repeatClear))) {
    throw new Error('Repeating tasks need a due date; clear repeat too.');
  }
  let task;
  let dueDate = due;
  if (repeat || dueClear) {
    const current = Tasks.Tasks.get(listId, f.task);
    if (!current || current.id !== f.task || current.deleted) throw new Error('Task not found.');
    if (repeat) {
      if (current.parent) throw new Error('Subtasks cannot repeat.');
      const start = due || (current.due || '').slice(0, 10);
      if (!start) throw new Error('Set due_date to start repeating.');
      dueDate = firstDue_(repeat, start);
    }
    task = current;
  }
  if (dueClear) {
    // patch cannot remove a field, so send the whole task without its due date.
    delete task.due;
    if (f.title) task.title = f.title;
    if (f.notes) task.notes = f.notes === CLEAR ? '' : f.notes;
    task = Tasks.Tasks.update(task, listId, f.task);
  } else {
    const patch = {};
    if (f.title) patch.title = f.title;
    if (dueDate && (!task || (task.due || '').slice(0, 10) !== dueDate)) {
      patch.due = dueDate + 'T00:00:00.000Z';
    }
    if (f.notes) patch.notes = f.notes === CLEAR ? '' : f.notes;
    if (Object.keys(patch).length) task = Tasks.Tasks.patch(patch, listId, f.task);
  }
  // Stopping a repeat on its own changes only the Repeats tab, so there is no API write to confirm.
  if (task ? task.id !== f.task : !repeatClear) {
    throw new Error('Update not confirmed; verify before retrying.');
  }
  let message = task ? 'Updated in Google Tasks.' : 'Updated.';
  if (repeatClear) {
    endRule_(rule, 'STOPPED', 'Stopped by UPDATE.');
    message += ' Repeat stopped.';
  } else if (repeat && rule) {
    Object.assign(rule.values, {[R.rule]: formatRepeat_(repeat), [R.anchor]: dueDate,
      [R.due]: dueDate, [R.count]: '1', [R.title]: task.title || rule.values[R.title]});
    writeRule_(rule);
    message += ' Repeat changed to ' + formatRepeat_(repeat) + ' from ' + dueDate + '.';
  } else if (repeat) {
    addRule_(ctx, f.task, listId, task.title || f.title, repeat, dueDate);
    message += ' Now repeats ' + formatRepeat_(repeat) + ' from ' + dueDate + '.';
  } else if (rule && (due || f.title)) {
    // Moving the current occurrence's date re-anchors the series on that date.
    if (due) rule.values[R.anchor] = rule.values[R.due] = due;
    if (f.title) rule.values[R.title] = f.title;
    writeRule_(rule);
  }
  return {taskId:f.task, message};
}

// ---- Lists -----------------------------------------------------------------

function allLists_(ctx) {
  if (!ctx.lists) {
    const out = [];
    let token;
    do {
      const opts = {maxResults:100};
      if (token) opts.pageToken = token;
      const page = Tasks.Tasklists.list(opts);
      (page.items || []).forEach(l => out.push(l));
      token = page.nextPageToken;
    } while (token);
    ctx.lists = out;
  }
  return ctx.lists;
}

// Accepts a list_id or an exact (case-insensitive) list title; blank means the default list.
function resolveList_(ctx, value, idOnly) {
  const v = txt_(value);
  if (!v) return ctx.defaultList;
  const lists = allLists_(ctx);
  if (lists.some(l => l.id === v)) return v;
  if (idOnly) throw new Error('Use the exact list_id from the Lists tab.');
  const hits = lists.filter(l => txt_(l.title).toLowerCase() === v.toLowerCase());
  if (hits.length !== 1) {
    throw new Error(hits.length ? 'List title is ambiguous; use its list_id.' : 'List not found: ' + v);
  }
  return hits[0].id;
}

function listForTask_(ctx, taskId, rule) {
  if (rule) return rule.values[R.list];
  const sheet = ctx.ss.getSheetByName('Tasks');
  const last = sheet ? sheet.getLastRow() : 0;
  if (last >= 2) {
    const hit = sheet.getRange(2, 1, last - 1, TASK_HEADERS.length).getValues()
      .find(r => txt_(r[0]) === taskId);
    if (hit && txt_(hit[6])) return txt_(hit[6]);
  }
  return ctx.defaultList;
}

// ---- Snapshot ----------------------------------------------------------------

function syncTasks_(ctx) {
  ctx.lists = null;
  const lists = allLists_(ctx);
  const repeats = new Map(rules_(ctx).filter(isLive_).map(r => [r.values[R.task], r.values[R.rule]]));
  const rows = [];
  const listRows = [];
  lists.forEach(list => {
    listRows.push([list.id, list.title || '', list.id === ctx.defaultList ? 'yes' : '',
      list.updated || ''].map(cellText_));
    let token;
    do {
      const options = {maxResults:100, showCompleted:false, showHidden:false, showDeleted:false};
      if (token) options.pageToken = token;
      const page = Tasks.Tasks.list(list.id, options);
      (page.items || []).forEach(task => rows.push([
        task.id, task.title || '', (task.due || '').slice(0, 10), task.status || '',
        task.updated || '', list.title || '', list.id, task.parent || '', task.position || '',
        task.notes || '', repeats.get(task.id) || '', task.webViewLink || ''
      ].map(cellText_)));
      token = page.nextPageToken;
    } while (token);
  });
  // Fetch first; keep the older snapshot if any API request fails.
  writeTable_(ctx.ss.getSheetByName('Tasks'), rows, TASK_HEADERS.length);
  writeTable_(ctx.ss.getSheetByName('Lists'), listRows, LIST_HEADERS.length);
  ctx.ss.getSheetByName('Bridge').getRange('B7').setValue(new Date().toISOString());
}

function writeTable_(sheet, rows, width) {
  if (rows.length + 1 > sheet.getMaxRows()) {
    sheet.insertRowsAfter(sheet.getMaxRows(), rows.length + 1 - sheet.getMaxRows());
  }
  const last = sheet.getLastRow();
  if (rows.length) sheet.getRange(2, 1, rows.length, width).setNumberFormat('@').setValues(rows);
  if (last > rows.length + 1) {
    sheet.getRange(rows.length + 2, 1, last - rows.length - 1, width).clearContent();
  }
}

// ---- Repeating tasks ---------------------------------------------------------
// The Tasks REST API has no recurrence, so the bridge keeps each rule in the
// Repeats tab and creates the next occurrence when the current one is completed.

function rules_(ctx) {
  const sheet = ctx.ss.getSheetByName('Repeats');
  const last = sheet ? sheet.getLastRow() : 0;
  if (last < 2) return [];
  return sheet.getRange(2, 1, last - 1, REPEAT_HEADERS.length).getValues().map((row, i) => ({
    sheet, row: i + 2,
    values: row.map(v => v instanceof Date ? Utilities.formatDate(v, ctx.tz, 'yyyy-MM-dd') : txt_(v))
  }));
}
function isLive_(rule) { return ['ACTIVE','GENERATING'].includes(rule.values[R.state]); }
function findRule_(ctx, taskId) {
  return rules_(ctx).find(r => r.values[R.task] === taskId && isLive_(r)) || null;
}
function writeRule_(rule) {
  rule.values[R.changed] = new Date().toISOString();
  rule.sheet.getRange(rule.row, 1, 1, REPEAT_HEADERS.length).setNumberFormat('@')
    .setValues([rule.values.map(cellText_)]);
}
function addRule_(ctx, taskId, listId, title, repeat, dueDate) {
  const sheet = ctx.ss.getSheetByName('Repeats');
  const row = sheet.getLastRow() + 1;
  if (row > sheet.getMaxRows()) sheet.insertRowsAfter(sheet.getMaxRows(), 1);
  const rule = {sheet, row, values: ['r-' + Utilities.getUuid().slice(0, 8), taskId, listId, title,
    formatRepeat_(repeat), dueDate, dueDate, '1', 'ACTIVE', '', '']};
  writeRule_(rule);
  return rule;
}
function endRule_(rule, state, note) {
  rule.values[R.state] = state;
  rule.values[R.note] = note;
  writeRule_(rule);
  return {ended: note};
}

// Creates the next occurrence after the later of the current due date and today,
// so a late completion skips missed dates instead of creating overdue copies.
function advanceRule_(ctx, rule, source) {
  const v = rule.values;
  const repeat = parseRepeat_(v[R.rule]);
  const count = Number(v[R.count]) || 1;
  if (repeat.count && count >= repeat.count) return endRule_(rule, 'ENDED', 'Reached its COUNT.');
  const after = Math.max(dayNum_(v[R.due]), dayNum_(today_(ctx)));
  const next = nextOccurrence_(repeat, dayNum_(v[R.anchor]), after);
  if (next == null) return endRule_(rule, 'ENDED', 'No dates left before UNTIL.');
  v[R.state] = 'GENERATING';
  v[R.note] = 'Creating the next occurrence. If this stays, check Google Tasks before editing.';
  writeRule_(rule);
  SpreadsheetApp.flush();
  const title = txt_(source && source.title) || v[R.title];
  const body = {title, due: dayStr_(next) + 'T00:00:00.000Z'};
  if (source && source.notes) body.notes = source.notes;
  const task = Tasks.Tasks.insert(body, v[R.list]);
  if (!task || !task.id) throw new Error('Next occurrence returned no task ID; check Google Tasks.');
  Object.assign(v, {[R.task]: task.id, [R.title]: title, [R.due]: dayStr_(next),
    [R.count]: String(count + 1), [R.state]: 'ACTIVE', [R.note]: ''});
  writeRule_(rule);
  return {taskId: task.id, due: dayStr_(next)};
}
function advanceMessage_(result) {
  return result.ended ? 'Repeat ended: ' + result.ended
    : 'Next occurrence ' + result.taskId + ' due ' + result.due + '.';
}

// Polls lists with live rules for tasks completed or deleted outside the bridge.
function checkRepeats_(ctx) {
  const props = PropertiesService.getScriptProperties();
  const started = new Date().toISOString();
  const active = rules_(ctx).filter(r => r.values[R.state] === 'ACTIVE');
  const since = props.getProperty('REPEAT_CHECK_UTC');
  const byList = new Map();
  active.forEach(r => byList.set(r.values[R.list], (byList.get(r.values[R.list]) || []).concat([r])));
  let changed = false;
  const errors = [];
  byList.forEach((rules, listId) => {
    try {
      const seen = new Map();
      let token;
      do {
        const opts = {maxResults:100, showCompleted:true, showHidden:true, showDeleted:true};
        // Overlap the window; an already-advanced rule points at its new task.
        if (since) opts.updatedMin = new Date(Date.parse(since) - 10 * 60000).toISOString();
        if (token) opts.pageToken = token;
        const page = Tasks.Tasks.list(listId, opts);
        (page.items || []).forEach(t => seen.set(t.id, t));
        token = page.nextPageToken;
      } while (token);
      rules.forEach(rule => {
        const task = seen.get(rule.values[R.task]);
        if (!task) return;
        if (task.deleted) {
          endRule_(rule, 'STOPPED', 'Task deleted in Google Tasks.');
          changed = true;
        } else if (task.status === 'completed') {
          advanceRule_(ctx, rule, task);
          changed = true;
        }
      });
    } catch (error) {
      errors.push(String(error.message || error));
    }
  });
  if (errors.length) throw new Error(errors.join(' | '));
  props.setProperty('REPEAT_CHECK_UTC', started);
  return changed;
}

// Accepts a shortcut (daily, weekdays, weekly, biweekly, monthly, yearly) or an
// RRULE subset: FREQ, INTERVAL, BYDAY, BYMONTHDAY, COUNT, UNTIL.
function parseRepeat_(value) {
  let s = txt_(value).toUpperCase().replace(/^RRULE:/, '').replace(/\s+/g, '');
  if (REPEAT_SHORTCUTS[s]) s = REPEAT_SHORTCUTS[s];
  const parts = {};
  s.split(';').filter(Boolean).forEach(part => {
    const m = /^([A-Z]+)=([A-Z0-9,+-]+)$/.exec(part);
    if (!m || Object.prototype.hasOwnProperty.call(parts, m[1])) throw new Error('Invalid repeat rule: ' + value);
    parts[m[1]] = m[2];
  });
  const allowed = ['FREQ','INTERVAL','BYDAY','BYMONTHDAY','COUNT','UNTIL'];
  const bad = Object.keys(parts).filter(k => !allowed.includes(k));
  if (bad.length) throw new Error('Unsupported repeat part: ' + bad.join(', '));
  const r = {freq: parts.FREQ, interval: 1, byday: [], nth: 0, monthday: 0, count: 0, until: ''};
  if (!['DAILY','WEEKLY','MONTHLY','YEARLY'].includes(r.freq)) {
    throw new Error('repeat needs FREQ of DAILY, WEEKLY, MONTHLY or YEARLY (or a shortcut).');
  }
  const int = (text, lo, hi, name) => {
    if (!/^-?\d+$/.test(text) || +text < lo || +text > hi) throw new Error('Invalid ' + name + ': ' + text);
    return +text;
  };
  if (parts.INTERVAL) r.interval = int(parts.INTERVAL, 1, 999, 'INTERVAL');
  if (parts.BYDAY) {
    const days = parts.BYDAY.split(',');
    if (r.freq === 'MONTHLY') {
      const m = /^([+-]?[1-5])(SU|MO|TU|WE|TH|FR|SA)$/.exec(days[0]);
      if (days.length !== 1 || !m || +m[1] === 0) {
        throw new Error('Monthly BYDAY takes one ordinal weekday, like 2TU or -1FR.');
      }
      r.nth = +m[1];
      r.byday = [m[2]];
    } else if (r.freq === 'YEARLY') {
      throw new Error('Yearly rules repeat on the start date; BYDAY is not supported.');
    } else {
      if (days.some(d => !WEEKDAYS.includes(d)) || new Set(days).size !== days.length) {
        throw new Error('Invalid BYDAY: ' + parts.BYDAY);
      }
      r.byday = WEEKDAYS.filter(d => days.includes(d));
    }
  }
  if (parts.BYMONTHDAY) {
    if (r.freq !== 'MONTHLY' || r.nth) throw new Error('BYMONTHDAY only works alone in MONTHLY rules.');
    r.monthday = int(parts.BYMONTHDAY, -1, 31, 'BYMONTHDAY');
    if (r.monthday === 0) throw new Error('Invalid BYMONTHDAY: 0');
  }
  if (parts.COUNT && parts.UNTIL) throw new Error('Use COUNT or UNTIL, not both.');
  if (parts.COUNT) r.count = int(parts.COUNT, 1, 1000, 'COUNT');
  if (parts.UNTIL) {
    const m = /^(\d{4})-?(\d{2})-?(\d{2})/.exec(parts.UNTIL);
    if (!m) throw new Error('UNTIL must be YYYYMMDD.');
    r.until = normalizeDate_(m[1] + '-' + m[2] + '-' + m[3], 'UTC').slice(0, 10);
  }
  return r;
}

function formatRepeat_(r) {
  const out = ['FREQ=' + r.freq];
  if (r.interval > 1) out.push('INTERVAL=' + r.interval);
  if (r.byday.length) out.push('BYDAY=' + (r.nth ? r.nth + r.byday[0] : r.byday.join(',')));
  if (r.monthday) out.push('BYMONTHDAY=' + r.monthday);
  if (r.count) out.push('COUNT=' + r.count);
  if (r.until) out.push('UNTIL=' + r.until.replace(/-/g, ''));
  return out.join(';');
}

// Day numbers are whole days since 1970-01-01 (UTC), which keeps date math exact.
function dayNum_(text) { return Date.parse(text + 'T00:00:00.000Z') / DAY_MS; }
function dayStr_(n) { return new Date(n * DAY_MS).toISOString().slice(0, 10); }
function today_(ctx) { return ctx.today || Utilities.formatDate(new Date(), ctx.tz, 'yyyy-MM-dd'); }
function monthDays_(y, m) { return new Date(Date.UTC(y, m + 1, 0)).getUTCDate(); }

function matchesRepeat_(r, anchor, d) {
  const a = new Date(anchor * DAY_MS);
  const x = new Date(d * DAY_MS);
  const weekday = WEEKDAYS[x.getUTCDay()];
  if (r.freq === 'DAILY') {
    return (d - anchor) % r.interval === 0 && (!r.byday.length || r.byday.includes(weekday));
  }
  if (r.freq === 'WEEKLY') {
    const days = r.byday.length ? r.byday : [WEEKDAYS[a.getUTCDay()]];
    const monday = n => n - (n + 3) % 7;
    return days.includes(weekday) && ((monday(d) - monday(anchor)) / 7) % r.interval === 0;
  }
  const y = x.getUTCFullYear();
  const m = x.getUTCMonth();
  const dom = x.getUTCDate();
  const last = monthDays_(y, m);
  if (r.freq === 'MONTHLY') {
    const months = (y - a.getUTCFullYear()) * 12 + m - a.getUTCMonth();
    if (months % r.interval) return false;
    if (r.nth) {
      if (weekday !== r.byday[0]) return false;
      return r.nth > 0 ? Math.ceil(dom / 7) === r.nth : Math.ceil((last - dom + 1) / 7) === -r.nth;
    }
    const target = r.monthday || a.getUTCDate();
    // Clamp to short months: the 31st falls on the 30th or the 28th/29th.
    return dom === (target === -1 ? last : Math.min(target, last));
  }
  return (y - a.getUTCFullYear()) % r.interval === 0 && m === a.getUTCMonth() &&
    dom === Math.min(a.getUTCDate(), last);
}

function nextOccurrence_(r, anchor, after) {
  const until = r.until ? dayNum_(r.until) : Infinity;
  const limit = after + 400 * r.interval + 400;
  for (let d = Math.max(after + 1, anchor); d <= limit && d <= until; d++) {
    if (matchesRepeat_(r, anchor, d)) return d;
  }
  return null;
}

// Moves a start date forward to the first date the rule actually lands on.
function firstDue_(r, start) {
  const day = dayNum_(start);
  if (matchesRepeat_(r, day, day)) {
    if (r.until && day > dayNum_(r.until)) throw new Error('UNTIL is before the first due date.');
    return start;
  }
  const first = nextOccurrence_(r, day, day);
  if (first == null) throw new Error('The repeat rule has no dates on or after ' + start + '.');
  return dayStr_(first);
}

// ---- Helpers -----------------------------------------------------------------

function status_(ss, state, error) {
  const bridge = ss.getSheetByName('Bridge');
  bridge.getRange('B3').setValue(state);
  bridge.getRange('B6').setValue(new Date().toISOString());
  bridge.getRange('B8').setValue(cellText_(error || ''));
}

function normalizeDate_(value, timezone) {
  if (value == null || value === '') return '';
  const date = value instanceof Date ? Utilities.formatDate(value, timezone, 'yyyy-MM-dd') : txt_(value);
  if (!/^\d{4}-\d{2}-\d{2}$/.test(date)) {
    throw new Error('due_date must be YYYY-MM-DD (time is not supported).');
  }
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
