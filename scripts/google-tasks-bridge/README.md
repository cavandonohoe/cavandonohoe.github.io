# Google Tasks bridge

A private, spreadsheet-bound Google Apps Script worker that allows an authorized
spreadsheet connector to queue Google Tasks changes. This repository contains
**source code only**; the live spreadsheet, tasks, queue rows, task list IDs,
OAuth credentials, and script properties must remain private.

## Behavior (v2.0.0)

The worker checks one private spreadsheet every five minutes. Date-only tasks
are visible in Google Calendar with Tasks enabled. The spreadsheet has these
tabs:

- **Queue**: commands to run (below).
- **Tasks**: snapshot of open tasks in every list, with `list`, `list_id`,
  `parent` (for subtasks), `position`, `notes`, `repeat` and `link` columns.
- **Lists**: every task list, its ID, and which one is the default.
- **Repeats**: one row per repeat rule (see Repeating tasks).
- **Bridge**: version, state, last poll, last sync, last error.

The queue has these columns:

| request_id | action | task_id | title | due_date | notes | status | result | processed_utc | list | parent | previous | repeat |
|---|---|---|---|---|---|---|---|---|---|---|---|---|

Provide a unique request ID and set status to PENDING. Leave unused columns
blank; a command that gets a column it does not use is rejected. `list` takes a
list ID or an exact list title and defaults to the default list. For commands
on an existing task, a blank `list` is looked up from the Tasks tab.

| action | uses | what it does |
|---|---|---|
| CREATE | title, due_date, notes, list, parent, previous, repeat | New task. `parent` makes it a subtask; `previous` places it after that sibling. |
| UPDATE | task_id, title, due_date, notes, list, repeat | Changes only the filled fields. `__CLEAR__` clears notes, due_date, or repeat. |
| COMPLETE | task_id, list | Marks done. On a repeating task, also creates the next occurrence. |
| UNCOMPLETE | task_id, list | Marks a completed task not done again. |
| SKIP | task_id, list | Repeating tasks only: creates the next occurrence, deletes this one. |
| DELETE | task_id, list | Deletes the task (and stops its repeat). Refuses assigned or missing tasks. |
| MOVE | task_id, list, parent, previous | Reorders, nests/un-nests, or moves to another list (`list` is the destination; blank `parent` means top level). |
| CLEAR_COMPLETED | list | Hides all completed tasks in the list, like "Delete all completed" in the app. |
| CREATE_LIST | title | New list; its ID is written to the `list` column. |
| RENAME_LIST | list, title | Renames a list. |
| DELETE_LIST | list | Deletes a list **and all its tasks**. Needs the exact list ID; refuses the default list. |
| SYNC | (none) | Refreshes the Tasks and Lists tabs. |

DONE indicates success; ERROR or PROCESSING requires reconciliation before
another attempt. Never replay an uncertain mutation blindly. Never submit
DELETE or DELETE_LIST based on a title alone or without an explicit request.

### Repeating tasks

The Tasks REST API has no recurrence field (repeat settings made in the Tasks
app are not visible to it), so the bridge runs repeats itself. A rule lives in
the Repeats tab and follows one task at a time. When that task is completed,
through COMPLETE or directly in the Tasks app or Calendar, the bridge creates
the next occurrence with the same title and notes and moves the rule to it.
Completions made in the app are picked up on the next poll.

`repeat` takes a shortcut (`daily`, `weekdays`, `weekly`, `biweekly`,
`monthly`, `yearly`) or an RRULE subset, which covers the Tasks app's repeat
options:

| Example | Meaning |
|---|---|
| `FREQ=DAILY;INTERVAL=3` | Every 3 days |
| `FREQ=WEEKLY;INTERVAL=2;BYDAY=MO,TH` | Every other week on Monday and Thursday |
| `FREQ=MONTHLY;BYMONTHDAY=15` | The 15th of each month (`-1` is the last day) |
| `FREQ=MONTHLY;BYDAY=2TU` | The second Tuesday of each month (`-1FR` is the last Friday) |
| `FREQ=YEARLY` | Every year on the start date |
| `...;COUNT=10` or `...;UNTIL=20271231` | Ends after 10 occurrences, or after that date |

- The due date is the start date (today if blank). If it does not fall on the
  schedule, it moves forward to the first date that does.
- Monthly days past the end of a short month land on its last day; Feb 29
  yearly lands on Feb 28.
- A late completion skips missed dates: the next occurrence is the first
  scheduled date after both the old due date and today.
- UPDATE with a new due date re-anchors the series on that date. UPDATE with
  a new `repeat` replaces the rule. `repeat=__CLEAR__` stops it.
- DELETE (in the queue or the app) stops the series; SKIP keeps it going.
- Subtasks cannot repeat.
- A rule left in GENERATING means a next-occurrence write was interrupted.
  Check Google Tasks, then fix the row's `task_id`, `current_due` and `state`
  (ACTIVE) by hand. The bridge never retries it on its own.

### Not supported by the Tasks API

Times of day (the API stores the date only), starring, assigning to others,
and native Tasks-app repeat rules. See Planned below.

### Upgrading from v1

Deploying v2 over the live v1 project needs no reinstall. On its next poll the
worker appends the new Queue and Tasks columns, adds the Lists and Repeats
tabs, and keeps the existing trigger, list ID and queue rows.

Install this worker only on a new, private spreadsheet: paste src/Code.gs into
a bound Apps Script project, enable the Google Tasks v1 advanced service, and
run setupBridge once. The existing live installation should **not** be reset;
it already has a time trigger and private list ID.

## Testing

From this directory, run `node --test tests/*.test.cjs`. The tests mock the
Google Tasks service; they do not touch a real account. CI also installs and
runs the same pinned clasp CLI as production, without credentials, when the bridge
or its deployment workflow changes. The deployed v1.1 create, update, complete and delete paths were
also smoke-tested using a disposable task; v2 has not yet been smoke-tested
against a live account.

## Controlled deployment

The [official clasp CLI](https://developers.google.com/apps-script/guides/clasp)
supports Apps Script source synchronization. This bridge uses HEAD, not a
public web app or versioned API executable: updating HEAD updates the existing
time-triggered worker without reinstalling its trigger or resetting task data.

The manual GitHub Actions workflow **Deploy Google Tasks Apps Script** is
disabled until the repository variable `GOOGLE_TASKS_DEPLOY_ENABLED` is
explicitly set to `true`; it only runs from main with explicit confirmation.
It follows the same guarded deploy pattern as the repository's
[TOHS Apps Script workflow](../../docs/tohs-apps-script-deployment.md): it
runs tests, compares remote inventory, manifest and source baseline, checks
again before pushing, then verifies the uploaded source by reading it back.
It is not invoked by pull requests. The new deployment workflow itself has not
yet been exercised against the live project.

Source deployment uses the owner's explicitly approved, existing Apps Script
OAuth credential from the TOHS deployment, not the Tasks runtime OAuth grant.
The `google-tasks-bridge-production` environment supplies the independent owner
approval; only the subsequent job uses `tohs-apps-script-production` and its
existing protected `TOHS_CLASPRC_JSON` secret. No credential is copied or
printed and the existing TOHS workflow is unchanged. The following describes
initial setup or recovery:

1. Enable [Apps Script API access](https://script.google.com/home/usersettings)
   for the script owner's account. Use the existing protected Apps Script
   credential only with the owner's approval. If it expires, renew using the
   pinned npm release (`bash install-clasp.sh` from this directory) and
   `clasp login` in a trusted local terminal; source-management access is
   distinct from Tasks access and can cover other scripts owned by the account.
2. Use clasp to clone the existing script into an isolated, private directory;
   never clone over this repository or publish the raw backup. Compare it
   against the checked-in code and the exact manifest.
3. From this directory on main, calculate the two content fingerprints:
   `node deploy.cjs fingerprint /path/to/private/clone` (live) and
   `node deploy.cjs fingerprint` (candidate). Store the pair as JSON with
   string properties `live` and `target` only after reviewing every
   difference. Do not expose private source or hashes in public PRs.
4. Configure the GitHub environment `google-tasks-bridge-production`, restrict
   it to main, and enable reviewer approval. The subsequent deployment job uses
   the existing main-only `tohs-apps-script-production` environment; add only
   the distinct encrypted `GOOGLE_TASKS_SCRIPT_ID` and
   `GOOGLE_TASKS_BOOTSTRAP_JSON` secrets there. The existing TOHS Script ID and
   bootstrap are not used or modified. The shared OAuth credential remains
   under its existing name. Never share credentials in chat, a commit, or CI
   log. Set repository variable
   `GOOGLE_TASKS_DEPLOY_ENABLED=true` only after reviewing the setup.
5. Review every change to the deploy workflow and bridge code. Manually run
   **Deploy Google Tasks Apps Script** on main with confirmation. Verify the
   source readback and disposable-task smoke test. Remove the bootstrap secret
   after the first successful deployment; for future deployments supply the
   full commit SHA of the last verified deployment in the workflow input.
   If live source drifted, stop and reconcile privately rather than overriding
   the drift gate.

If the account has other sensitive scripts, consider keeping the deployment
credential in a separate private deployment repository or using a dedicated
deployment identity with only the target project's edit privileges. Public
source does not require public credentials. No credentials or IDs are provided
in this repo.

## Planned: native times and native recurrence

The bridge's repeat rules are its own. Google's official [Tasks MCP server](https://developers.google.com/workspace/tasks/guides/configure-mcp-server)
supports native scheduled times and recurrence that show up as repeating in
the Tasks app. Apps Script requires a separate AI-agent OAuth client and the
official OAuth2 library to access that server; its default OAuth token is
insufficient. Use Tasks-only access, keep the credential and refresh token
private, and verify the supported actions before enabling them. Native
recurrence cannot be added to an existing non-recurring task via update_task.
