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
Google Tasks service; they do not touch a real account. CI also installs and
runs the same pinned clasp CLI as production, without credentials, when the bridge
or its deployment workflow changes. The deployed v1.1 create, update, complete and delete paths were
also smoke-tested using a disposable task.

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

## Planned: native times and recurring tasks

Google's official [Tasks MCP server](https://developers.google.com/workspace/tasks/guides/configure-mcp-server)
supports native scheduled times and recurrence. Apps Script requires a separate
AI-agent OAuth client and the official OAuth2 library to access that server;
its default OAuth token is insufficient. Use Tasks-only access, keep the
credential and refresh token private, and verify the supported actions before
enabling them. Keep the working REST bridge isolated until the new authorization
and disposable-task tests succeed. Native recurrence cannot be added to an
existing non-recurring task via update_task.
