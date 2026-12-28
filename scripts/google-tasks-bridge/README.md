# Google Tasks bridge

A private, spreadsheet-bound Google Apps Script worker that allows an authorized
spreadsheet connector to queue Google Tasks changes. This repository contains
**source code only**; the live spreadsheet, tasks, queue rows, task list IDs,
OAuth credentials, and script properties must remain private.

## Current production behavior (v1.1.0)

Supported commands: CREATE, UPDATE, COMPLETE, DELETE, SYNC. The worker checks
one private spreadsheet every five minutes. Date-only tasks are visible in
Google Calendar with Tasks enabled. Native times and recurring tasks are not
supported by the standard Tasks REST API; do not simulate them with calendar
events or repeated task creation without an explicit request.

The queue has these columns:

| request_id | action | task_id | title | due_date | notes | status | result | processed_utc |
|---|---|---|---|---|---|---|---|---|

- Provide a unique request ID and set status to PENDING.
- CREATE accepts title, optional YYYY-MM-DD date, and notes. Leave task_id blank.
- UPDATE accepts the exact task ID and title, date, or notes, leaving other
  fields blank to preserve them. Use __CLEAR__ to clear notes.
- COMPLETE and DELETE require the precise task ID and blank replacement fields.
  DELETE refuses assigned, missing, or already-deleted tasks; never submit it
  based on title alone or without an explicit deletion request.
- SYNC takes no task fields. It refreshes the active Tasks tab.
- DONE indicates success; ERROR or PROCESSING requires reconciliation before
  another attempt. Never replay an uncertain mutation blindly.

Install this worker only on a new, private spreadsheet: paste src/Code.gs into
a bound Apps Script project, enable the Google Tasks v1 advanced service, and
run setupBridge once. The existing live installation should **not** be reset;
it already has a time trigger and private list ID.

## Testing

From this directory, run `node --test tests/*.test.cjs`. The tests mock the
Google Tasks service; they do not touch a real account. CI runs when bridge files
change. The deployed v1.1 create, update, complete and delete paths were
also smoke-tested using a disposable task.

## Controlled deployment

The [official clasp CLI](https://developers.google.com/apps-script/guides/clasp)
supports Apps Script source synchronization. This bridge uses HEAD, not a
public web app or versioned API executable: updating HEAD updates the existing
time-triggered worker without reinstalling its trigger or resetting task data.

The manual GitHub Actions workflow **Deploy Apps Script** is inactive until
deployment credentials are configured, and only runs from main with explicit
confirmation. It runs tests, checks the remote file inventory, and then
pushes the source and manifest. It is not invoked by pull requests. This workflow
has not yet been exercised against the live project.

Setup requires a **separate** authorization for source deployment (not the
Tasks runtime OAuth grant):

1. Enable the Apps Script API access setting in the Google account that owns
   the script; if required enable the Apps Script API for the OAuth client.
2. In a trusted local terminal, install the official pinned clasp release
   (`npm install -g @google/clasp@3.5.0`) and authorize with an appropriate
   OAuth client using `clasp login`. Review the requested permissions carefully:
   source-management access is distinct from Tasks access and can cover other
   Apps Script projects owned by the account.
3. Configure the GitHub environment `apps-script-production`, restrict it to
   main, and enable reviewer approval if available. Save the script ID as the
   environment variable `APPS_SCRIPT_ID`. Save the local clasp credential
   file contents as the encrypted environment secret `CLASPRC_JSON`.
   Enter the secret directly in GitHub settings; never share it in chat, add
   it to a commit, or expose it to a PR or public build.
4. Review every change to the deploy workflow and bridge code. Manually run
   **Deploy Apps Script** on main with confirmation. Verify the result using
   a disposable task and the private queue before trusting a release.

If the account has other sensitive scripts, consider keeping the deployment
credential in a separate private deployment repository or using a dedicated
deployment identity with only the target project's edit privileges. Public
source does not require public credentials. No credentials or IDs are provided
in this repo.

## Planned: native times and recurring tasks

Google's official [Tasks MCP server](https://developers.google.com/workspace/tasks/guides/configure-mcp-server)
supports native scheduled times and recurrence. Apps Script requires a separate
AI-agent OAuth client and the official OAuth2 library to access that server;
its default OAuth token is insufficient. Use Tasks-only access, keep the
credential and refresh token private, and verify the supported actions before
enabling them. Keep the working REST bridge isolated until the new authorization
and disposable-task tests succeed. Native recurrence cannot be added to an
existing non-recurring task via update_task.
