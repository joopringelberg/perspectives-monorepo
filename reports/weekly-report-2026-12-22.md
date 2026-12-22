# Weekly Progress Report – 2026-12-22

### 🎯 Top Achievements

- **More useful ordering:** ARC queries can sort results, and eligible tables support drag-and-drop and keyboard reordering ([#589](https://github.com/joopringelberg/perspectives-monorepo/pull/589), [#592](https://github.com/joopringelberg/perspectives-monorepo/pull/592)). A [data upgrade](https://github.com/joopringelberg/perspectives-monorepo/commit/deb61280d9641e6b6d3321dc0181a78d5507b91d) adds ordering metadata to existing Stadskamers records.

- **Safer model publication:** Repository models and their attachments are now written and validated as revision-checked bundles, with a last-known-good recovery copy; a [follow-up](https://github.com/joopringelberg/perspectives-monorepo/commit/4bb3dedc124c6bd3aed710fa5886d552d5c3cc96) reduces redundant repository traffic.

- **More adaptable MyContexts:** Users can switch roles from the title bar and choose a persistent Classic or Business theme ([role switching](https://github.com/joopringelberg/perspectives-monorepo/commit/47dfbb11dd1441b270078807da76ec3fb939add6), [themes](https://github.com/joopringelberg/perspectives-monorepo/commit/884cd292627c85bf319e418336ea2b92968f8d95)).

- **Smoother and safer tables:** Editing restores focus, newly created rows can be edited directly, and removal now asks for confirmation ([editing](https://github.com/joopringelberg/perspectives-monorepo/commit/ced59ba662f6d36202e1fcad0748f8be4bf9f377), [confirmation](https://github.com/joopringelberg/perspectives-monorepo/commit/dfb889b02f89a9f57312f743b115a3e5610f20ce)).

- **Stadskamers workflow improvements:** The model adds attended-meeting views and a reminder for supervisors when a dated progress report is more than 26 weeks old ([commit](https://github.com/joopringelberg/perspectives-monorepo/commit/fb91378435560e02a23fe3e691083fa82d29a6e7)).

### 🐛 Key Bugs Fixed

- **Tables disappearing after row creation:** Optional edit state no longer hides the table; a Mac-compatible creation shortcut was also added ([commit](https://github.com/joopringelberg/perspectives-monorepo/commit/054d8104a2215cd5c15653cc6d4a23787ad56750)).
- **Model publication could leave inconsistent artifacts:** Revision-checked bundle writes and readback verification detect conflicts or incomplete model data rather than reporting success ([commit](https://github.com/joopringelberg/perspectives-monorepo/commit/f46832c3570d01e4c19f63db3be10c61e27ef371)).
- **Navigation disappeared while scrolling:** The top navbar now stays visible ([commit](https://github.com/joopringelberg/perspectives-monorepo/commit/31c089cf0bf6d33bd84d75a5a9b638f604fba17d)).

### 📊 Impact

Users gain more control over ordered lists, navigation and presentation, while model authors get stronger safeguards against inconsistent repository saves. Stadskamers staff gain better visibility into meetings and overdue reporting.

### ⚠️ Concerns

- **Deployment coordination:** Ranked tables require the updated System model and regenerated GUI dependencies; sorting also requires an updated runtime. Full PDR synchronization and live MyContexts integration remain to be exercised ([#592](https://github.com/joopringelberg/perspectives-monorepo/pull/592), [#589](https://github.com/joopringelberg/perspectives-monorepo/pull/589)).
- **Concurrent ordering:** Offline or concurrent additions can produce equal ranks; the implementation breaks ties deterministically but is not a distributed sequence CRDT.
- **Review and feedback limits:** Some large direct-commit diffs were truncated during review, so conclusions are limited to visible patches. Layer 1 tests no longer run on push; they remain on qualifying pull requests and a weekday schedule.

### 🎯 Focus for Next Week

- Publish the updated System model, regenerate dependencies, and exercise ranked tables and the Stadskamers upgrade end to end.
- Validate concurrent and offline ordering behavior and check table editing, deletion confirmation and themes in the live app.
- Verify model-bundle recovery and maintain independent repository backups; the recovery copy is stored in the same database.
