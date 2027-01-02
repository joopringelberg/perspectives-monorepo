# MyContexts desktop: milestone plan

This plan decides what is worked on next for the Tauri desktop version of
MyContexts/PDR, and in what order. Where another document gives a different
order, this one applies.

## Milestones

**Current milestone: M9**

- [x] ~~**M1 — The real PDR runs on durable storage, without a window**~~ — reached 2026-12-28;
  `test:m1` passed (29 tests, including 20 forced kills); commit ebb135064
- [x] ~~**M2 — MyContexts can be installed and used in the desktop app**~~ — reached 2026-12-28;
  `test:m2` passed (9 tests that operate the real app); commit af39f102a
- [x] ~~**M3 — Quitting, crashing, sleeping and upgrading are safe**~~ — reached 2026-12-28;
  `test:m3` passed (7 tests in the real app; sleep is imitated by suspending it); commit be6e034d0
- [x] ~~**M4 — Desktop and browser users work together**~~ — reached 2026-12-29;
  `test:m4` passed (6 tests with the real app, Chrome and a local RabbitMQ); commit 2efbe6cf1
- [x] ~~**M5 — Automatic backup, and a planned move to another computer**~~ — reached 2026-12-29;
  `test:m5` passed (13 tests, 8 of them with the real PDR, app, Chrome and RabbitMQ); commit 4883c6e49
- [x] ~~**M6 — An app to hand to a co-worker**~~ — reached 2026-12-29;
  `test:release` passed (30 tests of M2 to M5 with the packaged app); commit eb0be5efb
- [x] ~~**M7 — Recovery after losing a computer**~~ — reached 2027-01-01;
  `test:m7` passed (30 tests, 8 of them with the real app as five computers, Chrome and RabbitMQ); commit 416a02d78
- [x] ~~**M8 — Moving an existing browser installation to the desktop**~~ — reached 2027-01-01;
  `test:m8` passed (9 tests, 6 of them with Chrome, the real app and RabbitMQ); commit 4f1a07028
- [ ] **M9 — The app updates itself** — built; `test:m9` passed on 2027-01-02 (9 tests with the packaged app, 1 of
  them with Chrome and RabbitMQ); commit 3eeb0ab7e. To be crossed off when Joop has made the signing key and the first
  signed version is on the server; see "Needed from Joop" there
- [ ] **M10 — Several profiles, side by side**
- [ ] **M11 — Windows and Linux**

## Instructions for Copilot

1. **Work on the current milestone as a whole.** Split it into todos and keep
   going until every "Done when" item holds. A finished subtask is not a reason
   to stop or to ask what is next.
2. **Stop early only** for an item listed under "Needed from Joop", for a
   decision that changes what users experience and has no default here, or for a
   blocker that survived several different attempts. State the blocker and the
   exact next step.
3. **Build only what the current milestone's "Done when" list needs.** Put other
   ideas under [Later](#later-separate-plans) in one line. Do not add diagnostic
   apps, helpers without a caller, or research documents.
4. **Use the defaults in this plan** instead of reopening them. If the evidence
   contradicts a default, change it in the [decision log](#decision-log) and say why.
5. **Give each milestone one acceptance command**, `test:m1`, `test:m2` and so on,
   in this package's `package.json`. Commands of reached milestones must keep passing.
6. **Cross off a milestone as soon as it is reached, in the same set of changes.**
   - Do this only after running the acceptance command and checking every
     "Done when" item. Never cross off a milestone that is partly done.
   - Tick the box, strike through the title and add the evidence:
     `- [x] ~~**M1 — …**~~ — reached 2027-01-15; test:m1 passed; commit abc1234`
     (write `uncommitted` if there is no commit yet).
   - Tick its "Done when" items and move **Current milestone** to the next one.
   - If a later change breaks a reached milestone, untick it and repair it first.
7. **Report against the milestone**: which "Done when" items hold, which do not,
   and what comes next. Do not present groundwork as a milestone.
8. **Do not commit unless asked.**
9. **Use synthetic accounts and data only in tests.** Never touch a real
   installation, browser profile or existing test snapshot.
10. **Keep the browser version working.** Shared behaviour belongs in the shared
    packages; this package contains only what is specific to the desktop.
11. **Keep the Mac awake during long runs** with `caffeinate -i <command>`, lid open.
    Sleep has already caused timeouts that looked like hangs.

## Why this order

Earlier work went deep into restoring an old copy safely before there was a
desktop application to restore. That left many tested parts that nothing uses.
This plan first makes one working application and then makes it safe, step by step.

A **planned move** is also much easier than **recovery after loss**. If the old
copy is shut down cleanly and writes nothing afterwards, the new copy simply
continues. Only a backup that is *older* than the lost installation needs help
from peers. The planned move therefore comes in M5 and recovery after loss in M7.

## Architecture defaults

| Subject | Default |
|---|---|
| Where the PDR runs | In a Node process started by Tauri. A SharedWorker on Tauri's own origin cannot open IndexedDB on the tested macOS version. |
| User interface | The existing MyContexts build, connected through `perspectives-proxy`. |
| Storage | PouchDB on SQLite, with all PDR databases and the key-value data in **one file per installation**. One SQLite copy then captures all databases at the same moment. Proven in M1. |
| Keys | macOS Keychain. Private keys are never written to the SQLite file or a log. |
| Network | The PDR process connects to repositories, broker and CouchDB as the browser version does. The window loads only bundled content. |
| Messaging | The existing RabbitMQ broker. |
| First platform | macOS. |

---

## M1 — The real PDR runs on durable storage, without a window

**Result:** a production host process installs an account, stores data on disk and
still has it after a restart.

**Starts from:** `diagnostics/sidecar/`, the database and key-value hooks in the
Node build of `perspectives-core`, and the public model fixture server.

**Work:**
- Create the production host in `host/`, separate from `diagnostics/`. It accepts
  `createAccount`, `runPDR` and normal PDR requests.
- Build the SQLite storage and run one set of storage tests against both it and the
  existing in-memory PouchDB.
- Make installation reliable outside the browser. One earlier run ended silently
  with exit code 0 during model loading; find out why.

**Done when** `test:m1` shows, offline and against local model fixtures, that:
- [x] a new account is installed and the PDR starts through the normal proxy requests;
- [x] a context, a role, a property and a file survive a normal stop and start;
- [x] after 20 forced kills during writes, the PDR always starts, reads what was
      saved and can write again. Only changes from the PDR's 10-second save
      interval may be missing;
- [x] a missing or damaged database gives a clear error and is never silently
      replaced by an empty one;
- [x] the storage tests cover revisions, conflicts, deletions, attachments, views
      and replication.

**Not included:** window, Keychain (the test supplies keys), broker.

## M2 — MyContexts can be installed and used in the desktop app

**Result:** on a Mac you open the app, install a new account through the normal
screens, work in it, quit, reopen, and continue.

**Starts from:** the Tauri shell, the pipe bridge and binary transfer diagnostics,
and the Keychain prototype.

**Work:**
- Add a desktop channel to `perspectives-proxy` that carries all requests, responses,
  subscriptions and status messages.
- Put MyContexts' direct `idb-keyval` use behind one shared interface, with a
  browser and a desktop implementation.
- Store identity keys in the Keychain, both for a new account and for an existing
  account installed with its key file.
- Replace the "desktop is not ready" screen, for development builds only.
- Transfer files in bounded pieces.

**Done when** `test:m2` passes and these are checked in the app itself:
- [x] installing a new account and installing with an existing key file both work;
- [x] data and settings are present after quitting and reopening;
- [x] two windows show each other's changes, and closing one ends its subscriptions
      without disturbing the other;
- [x] a file of 32 MiB can be added, reopened and saved unchanged;
- [x] no private key appears in the SQLite file, window storage or logs;
- [x] the browser version still builds and its tests still pass.

## M3 — Quitting, crashing, sleeping and upgrading are safe

**Result:** the user never has to think about how or when the app stops.

**Starts from:** timed-transaction tracking, database closing, the lifecycle test
harness and `installation_store.rs`.

**Work:**
- Give the PDR one shutdown operation: refuse new work, finish accepted work, save
  everything, stop all background services, close storage, then report success or failure.
- Allow one running copy per installation; opening the app again shows the existing window.
- Restart the PDR process after a crash and reconnect the windows.
- Make a failed save visible: the PDR's `Save` request now reports success even when a
  role or context could not be saved.

**Done when** `test:m3` shows that:
- [x] quitting directly after a change loses nothing, and nothing is written after
      shutdown reports success;
- [x] a failed save or close is shown to the user and not recorded as a clean stop;
- [x] a killed PDR process restarts and open windows recover without reinstalling;
- [x] a second start cannot open the same installation twice;
- [x] the app works after sleep and wake;
- [x] an installation made by the previous version opens after an upgrade.

## M4 — Desktop and browser users work together

**Result:** a desktop user and a browser user exchange invitations and changes as
two browser users do now.

**Work:** run the existing broker connection in the desktop host, reconnect after
network loss and sleep, and give each installation its own queue.

**Done when** `test:m4` shows, with a real test broker, that:
- [x] a desktop and a browser installation connect through an invitation and see
      each other's changes in both directions;
- [x] changes made while either side is offline arrive after it reconnects, once;
- [x] two installations of the same user each receive messages from a peer;
- [x] a message that arrives during a crash is not lost.

**Not included:** sending file contents to peers. The browser version does not do
that for private files either.

**Needed from Joop:** permission to use a test broker, local or remote, with
synthetic accounts.

## M5 — Automatic backup, and a planned move to another computer

**Result:** losing the computer no longer means losing the data, and a user can
move to a new computer.

**Work:**
- Back up automatically to a folder the user chooses: all databases, files, settings
  and keys, from one moment, encrypted with a passphrase.
- Verify every backup by opening it. Show when the last verified backup was made
  and warn when it is too old.
- Planned move: make a final backup, permanently retire the old copy, and continue
  on the new computer.
- Open an ordinary, older backup **read-only**, so that all data can be consulted.

**Done when** `test:m5` shows that:
- [x] a backup made while the app is in use restores to exactly one moment, including
      files, waiting messages and keys;
- [x] an interrupted, damaged or incomplete backup is never presented as usable;
- [x] a moved installation can write directly and exchange changes with a peer, and
      the old copy refuses to start;
- [x] an older backup opens read-only: every change is refused and nothing is sent;
- [x] a wrong passphrase or missing key gives a clear message.

**Decided by Joop:** a forgotten passphrase makes a backup unusable. MyContexts has no
central party that could reset it.

## M6 — An app to hand to a co-worker

**Result:** Joop gives a file to a co-worker, who installs MyContexts and works with it.
There is no public release and no Apple Developer account.

**Work:** put Node and the PDR in the app, with a supported Node version; make a disk image with
instructions; keep a log that the user can send.

**Done when:**
- [x] `test:m2` to `test:m5` pass with the packaged app while it cannot read this repository
      or the Node of the computer;
- [x] one command makes a disk image with the app and instructions in Dutch and English;
- [x] a new version keeps the data (tested in M3; the identifier is fixed);
- [x] the user can find the log.

**To check by hand:** opening the downloaded app on another Mac, which macOS allows only
after a confirmation by the user.

## M7 — Recovery after losing a computer

**Result:** a user whose computer is lost restores the latest backup, declares it
the current copy, gets back what peers know, and can write again.

**Starts from:** the [recovery audit](../perspectives-core/design/recovery-persistence-audit.md),
peer delivery pages, history requests and the restored-copy block.

**Decided earlier:** the end user decides which copy continues, not a central service.

**Work:**
- Share the decision of the user with peers.
- Let peers return what they received from the lost installation after the backup,
  including the user's own changes. Current history requests skip those.
- Make sure the restored copy never reuses version numbers or causal counters.
- Let peers that know about the takeover refuse later changes from the old copy,
  keeping them visible for the user to decide on.
- Remove the read-only block only after these steps succeed.

**Done when** `test:m7` shows, with at least two peers, that:
- [x] changes made after the backup and received by a peer come back;
- [x] all copies end up equal and no version number or counter is used twice;
- [x] waiting messages are neither lost nor applied twice;
- [x] a reappearing old copy cannot overwrite newer data, and its changes are kept;
- [x] two competing takeover decisions lead to a visible choice, not silent loss;
- [x] the user sees which changes cannot be recovered, namely those never shared
      since the backup (since when, because nobody can know what they were);
- [x] interrupting recovery at any step leaves the copy read-only and resumable.

**For Joop to judge:** two choices that were made while he was away; see the decision log of
2026-12-29, "The decision to continue" and "A user may continue".

## M8 — Moving an existing browser installation to the desktop

**Result:** current users leave vulnerable browser storage without starting over.

**Work:** export the browser installation in the M5 backup format, retire it, and
continue on the desktop as a planned move. The browser cannot export its stored
private keys, so the user supplies the key file saved at installation; use the key
pair still kept in browser storage where it exists.

**Done when** `test:m8` shows that:
- [x] a synthetic browser installation with files and waiting messages moves completely
      and stays connected to its peers;
- [x] the browser copy refuses to start after a successful move and is untouched after
      a failed one;
- [x] a user without a key file is told so before anything changes.

**For Joop to judge:** what users without a key file are offered; see the decision log of 2027-01-01.

**To check by hand:** a move from Safari, where the PDR runs in a page. The test uses Chrome.

## M9 — The app updates itself

**Result:** new versions of the PDR, MyContexts and the app reach existing installations without sending disk
images around. The user hears that there is a new version, agrees, and goes on working in it.

**Starts from:** Tauri's updater, which checks a signature with a key of our own and needs no Apple Developer
account; `release/make.mjs`; the clean stop of M3; the backups of M5; and the data upgrades of the PDR. Models
need nothing: the PDR already gets new patches of them from the repository.

**Work:**
- Find out first, with the packaged app on a Mac, whether macOS asks again for approval of the app and for access
  to the keys after such an update. Choose the way with the fewest questions, and explain those that remain.
- Refuse data that a newer PDR has already upgraded. The app now only checks the format of the installation file,
  so that an older version can open such data and damage it. The same goes for backups and for files from a browser.
- Look for a new version at the start and once a day, and show what is new. Nothing is installed without consent.
- Before installing, stop the PDR cleanly and make a verified backup. Without backups set up, keep a copy of the
  installation file until the new version has started well.
- Let one command make a version with its signature and the description that the app looks for, ready to be put
  on the server. The private signing key never comes into this repository.

**Done when** `test:m9` shows, with the packaged app and a local server, that:
- [x] an installation finds a newer version, installs it after consent and starts again with all data, settings,
      keys and waiting messages, also when the new PDR upgrades the data;
- [x] an update that is damaged, not signed by us or older than the installed version is refused;
- [x] an update that is interrupted at any moment leaves a version that works, with its data;
- [x] when the PDR cannot stop or the backup fails, nothing is installed and the user can go on;
- [x] an older version refuses data and backups of a newer PDR with a clear message, and leaves them as they are;
- [x] without a connection, or when the server does not answer, the app works as usual.

**Not included:** going back to an older version after working in the new one, and updates without asking.

**Needed from Joop** (assistants never see the key or its password):
1. make the signing key and two backups of it, as in "The signing key" in the [README](README.md), and commit
   `release/updater.pub`;
2. run `make:release` and `publish:release`. The versions are at `https://mycontexts.com/versions/`; the first
   `publish:release` makes that directory.

**To check by hand:** one real update on the Mac of a co-worker. Versions up to 0.1.3 have no updater and must be
replaced by hand once more.

## M10 — Several profiles, side by side

**Result:** one person uses several MyContexts accounts on one computer, each in a profile of its own, and
has them open at the same time. Joop, for example, keeps his own account, BigBang (repositories and models)
and DirkGently (RabbitMQ) apart, as he now does with profiles in Chrome.

**Starts from:** the host, which opens any installation file that it is given; the lock for one running copy
(`single_copy.rs`); and the tests, which already run several installations on one Mac.

**Work:**
- Give each profile its own directory with the installation, lock and backup settings, and its own log and
  window storage. Separate window storage in WebKit needs macOS 14, and the app supports 13.5: find out what
  MyContexts keeps there and move what matters to the installation file.
- Run each open profile as a process of its own, so that a crash, a failed save or quitting affects only that one.
- Keep the present installation as the first profile, where it is, without moving or converting anything.
- Let the user add, name, open and recognise profiles: a menu, and the name in the title of each window.
- Start a new profile as an app without an installation. It offers a new account, a further installation and
  "Open a backup", so that an account can also move there from a browser.
- Keep the Keychain entries of profiles apart. Identity keys are now stored for each account: closing a backup
  in one profile would remove the keys of the same account in another.
- Put the name of the profile in the names of its backups, so that profiles can share a folder.
- Let an update of the app (M9) stop all open profiles first, and open them again afterwards.

**Done when** `test:m10` shows that:
- [ ] two profiles with different accounts are open at the same time, connect through an invitation and see each
      other's changes;
- [ ] data, settings, keys, files, logs and backups of one profile never appear in another;
- [ ] quitting, crashing or a failed save in one profile does not disturb the other, and opening a profile that
      is already open shows its windows;
- [ ] an installation made by the previous version opens as the first profile, unchanged;
- [ ] an account moves from a browser into a new profile while another profile is in use;
- [ ] a backup can be consulted in a profile of its own next to the installation that it was made from, and
      closing it leaves the keys of that installation alone;
- [ ] every window shows to which profile it belongs;
- [ ] the app updates itself while two profiles are open, and nothing is lost in either.

**Not included:** removing a profile with an installation in it, and a password for each profile. Whoever can
use the macOS account can open all its profiles.

## M11 — Windows and Linux

**Result:** the same application on Windows, then Linux.

**Work:** protected key storage, file permissions, process handling and packaging per
platform. The shared code should not need changes.

**Done when:**
- [ ] `test:m1` to `test:m10` pass on each platform;
- [ ] each platform has a signed or otherwise verifiable release that updates itself.

**Needed from Joop:** the supported versions, test machines and a Windows certificate.

---

## Later: separate plans

These matter, but the desktop milestones do not depend on them.

- **Alerts about libraries.** Checked and mostly solved for the app on 2026-12-29. Left: `i18next` and
  `uuid`, which need a larger step and which we do not use in the vulnerable way; the build and
  documentation tools; the TCP server; and `rusqlite`, which only the old experiments use.
- **A public macOS release**: sign and notarise (needs a paid Apple Developer account); limited
  permissions and content sources for the window (the theme fetches its font from Google); a log
  without private data; licences of all libraries; a security review; a build for Macs with an Intel
  chip. Before this, no sensitive data.
- **Postbox with enough capacity for long offline periods** (PGMQ/PostgreSQL instead
  of RabbitMQ). The desktop does not remove the risk of full queues. This can start
  after M4; see the [messaging handoff](../perspectives-core/design/mycontexts_messaging_supabase_handoff.md).
- **Very large transactions**, such as complete client dossiers, and sending file
  contents to peers. Best designed together with the postbox.
- **Speed of a change that is shared.** With a few open windows and one peer, setting a
  property took about 1 second in the desktop and 3 seconds in Chrome on the test computer,
  before and after M4.
- **After a recovery:** learning from a second installation of the same user; removing the old queue at
  the broker, which otherwise fills up; linking contexts that came back in the user's own overviews.
- **The ARC editor in the desktop app.** It connects to a SharedWorker, which the app does not have. Until then,
  an account that maintains models needs the browser for that.
- **Removing a moved installation** from the old computer or the browser. It keeps its data, in the browser
  with the keys, so that the last backup can be made again. In the browser, `manage.html` can already do it.
- **Saving the key file again** from a browser that still has the key pair, for a user who lost the file.
- **Moving an installation with its data in CouchDB** to the desktop.
- **Mobile.** M2's proxy channel and key-value interface are meant to be reused. The
  Node process is not: mobile needs its own way to run the PDR.

## Decision log

| Date | Decision | Reason |
|---|---|---|
| 2026-12-28 | Working application first; recovery after loss moved to M7 | Recovery work had no application to attach to |
| 2026-12-28 | One SQLite file per installation, to be proven in M1 | LevelDB prototype uses deprecated parts; one file gives a single-moment backup |
| 2026-12-28 | Planned move separated from recovery after loss | A cleanly retired copy leaves nothing to reconcile |
| 2026-12-28 | SQLite through `node:sqlite` and PouchDB's own LevelDB adapter is kept | It passes the same storage tests as in-memory PouchDB and survives forced kills |
| 2026-12-28 | The silent exit during model loading needs no change to the PDR | A time limit in the old test had stopped the model loader; reproduced on purpose |
| 2026-12-28 | Each window gets a `MessagePort` made by a small bridge, so `perspectives-proxy` needs no desktop channel of its own | Its existing channel for message ports carries requests, subscriptions and files unchanged |
| 2026-12-28 | Fixed in the PDR: installing an existing account on a second device | After reading the identity document, the PDR did not record how the installation's own roles were made, and stopped. The defect is not specific to the desktop |
| 2026-12-28 | The installation screen requires both files for a further installation | It silently made new keys for an existing identity when the key file was missing |
| 2026-12-28 | Stopping the PDR keeps the transaction flag for good after the last save | Nothing can then write any more, whatever is still waiting |
| 2026-12-28 | After a crash of the PDR the windows reload | All subscriptions are gone; a reload restores them with the code that already exists |
| 2026-12-28 | A crashed PDR is started again at most three times in five minutes | More often does not help and hides the problem |
| 2026-12-28 | The PDR compares its clock every minute instead of waiting an hour | A sleeping computer does not count its sleep, so the date could be wrong for an hour after waking |
| 2026-12-28 | Real sleep is checked by hand | A test cannot put this Mac to sleep and wake it without administrator rights |
| 2026-12-29 | The installation file makes the writes of a whole PDR transaction permanent at once | The PDR recorded a change of a peer as applied before it saved the result; a crash in between lost that change for good, whatever the broker delivered again |
| 2026-12-29 | After a failed save a new PDR takes over | The old one remembers changes that are not in the file |
| 2026-12-29 | Fixed in the PDR: after being offline, a change for several people was sent to only one of them | Waiting messages with the same time were taken for duplicates |
| 2026-12-29 | Fixed in the PDR: windows that open at the same time share one PDR | Each started its own, with its own memory and its own connection to the queue |
| 2026-12-29 | Fixed in MyContexts: the browser version starts without internet again | Since M2 it did not when the font of the theme could not be fetched |
| 2026-12-29 | `test:m4` uses its own network and virtual host instead of the local routing in `/etc/hosts` | It works on every computer with RabbitMQ and leaves other development data alone |
| 2026-12-29 | A backup every four hours, on request and at the start; a warning after three days | Losing at most half a working day, without filling the folder; a disk that is not connected for a day is not a problem yet |
| 2026-12-29 | Another process copies the installation file | When a process closes a file that SQLite has open, macOS drops the lock that keeps others out |
| 2026-12-29 | The old installation is retired before the last backup gets its name | A crash in between leaves no usable file, which can be made again; the other order could leave two installations that write |
| 2026-12-29 | A read-only copy skips the reactions to state changes | They act on behalf of the user. Without this, a backup of an older version could not be upgraded and opened |
| 2026-12-29 | M6 is now an app for a co-worker; the public release moved to Later | Joop does not plan a public or commercial release yet and has no Apple Developer account |
| 2026-12-29 | The app that is handed out has its own, permanent identifier | Its data and keys stay apart from those of the development app, and will still be found by a later signed release |
| 2026-12-29 | Text in Markdown links is escaped and has no script of its own | A field filled in by another user could run code in the window of the reader, in the browser and on the desktop |
| 2026-12-29 | The decision to continue with a backup is a signed message between PDRs, not a context in a model | It has to work before the restored copy may share anything, and needs no new version of model System. A context can still show it to others later |
| 2026-12-29 | A user may continue without contacts who do not answer; what he shares with them then stays locked | One contact who has stopped using MyContexts would otherwise block him for good. The lock makes sure that no version is used twice |
| 2026-12-29 | Recovered changes do not trigger automatic actions | The lost computer has already carried those out |
| 2026-12-29 | A restored copy gets its own queue at the broker | Otherwise the old computer could take its messages |
| 2026-12-29 | Decisions are only accepted with the key that the receiver already has of the user | With a public identifier, a message could bring its own key and retire the installation of somebody else |
| 2027-01-01 | Without a key file a browser installation stays where it is, and can be used as before. The user is told which file to look for, and that the browser in which he started can move without it | The browser cannot give its private keys. New keys would be a new identity to all contacts, or need a way to replace keys that others can trust |
| 2027-01-01 | The file of a browser has the documents of its databases; the app makes the installation file from them | A browser would need SQLite and PouchDB's LevelDB adapter to make that file. The lock, the checks and the use in the app are those of M5 |
| 2027-01-01 | During a move the browser only holds a lock, and records nothing until the file has been read back | The lock disappears with the page, so that a move that was cut off needs no repair |
| 2027-01-01 | The browser cannot know whether the user has kept the file, so it can make the file again | Only some browsers can write to a chosen place and read it back |
| 2027-01-01 | Several profiles come before Windows and Linux | Joop divides responsibilities over several accounts and needs them next to each other for further development. The other platforms then get profiles from the start |
| 2027-01-01 | Each open profile is a process of its own | Profiles are then as separate as two computers, and the present code for starting, stopping and crashing stays valid |
| 2027-01-01 | The app updates itself before it gets profiles | The PDR and MyContexts go on changing, and every app that is given out without an updater has to be replaced by hand |
| 2027-01-01 | Updates carry a signature of our own; an Apple Developer account is not needed for that | The app can then trust a version from the server. What macOS still asks has to be tested |
| 2027-01-02 | The old version gives the keys to the new one during an update | Each version is another program to the Keychain, which would ask for the password twice. A program can always read what it has stored itself. With that, macOS asks nothing after an update |
| 2027-01-02 | The user is asked before anything is fetched, not when it has been fetched | On a slow or expensive connection that is his decision as well |
| 2027-01-02 | The signature also covers the number of the version | The description on the server is not signed. Without this, an old version with a known defect could be presented as a new one |
| 2027-01-02 | Questions about updates are dialogs of the app, not of MyContexts | They are also possible when MyContexts cannot start, for example with data of a newer version, which an update solves |
| 2027-01-02 | The signing key is in the login keychain without any trusted program, and is used within one process | Every program of the user could otherwise read it, from the keychain or from the parameters of another program |
| 2027-01-02 | A packaged test app refuses to start without data and a keychain of its own | During the work on M9 a test without its settings opened the development installation of Joop |
