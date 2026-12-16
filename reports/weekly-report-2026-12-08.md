# Weekly Progress Report – 2026-12-08

### 🎯 Top Achievements

- **Stronger property provenance and authorization:** Property writes now retain authority evidence for later exports and peer delivery. Bootstrap key and public-history replay preserve construction and binding evidence while keeping private scaffolding out of public storage. Compiler diagnostics now identify affected properties and check inherited writing authority.

- **Safer bootstrap and model actions:** Setup work was delegated to native authorities, with installation-independent authority paths and explicit context actions with typed arguments. Reboot and group-registration models were updated to use owning roles, and regressions cover authority and provenance.

- **More reliable transaction processing:** RabbitMQ integration tests exercise durable settlement, individual acknowledgements, storage failures, and unreadable messages. State reevaluation, transaction ownership, and pending-transaction diagnostics and recovery received additional fixes and coverage.

- **Improved authoring and user workflows:** MyContexts now displays pending transactions in a wide dialog; the ARC editor surfaces live compiler diagnostics. The Stadskamers workflows, app navigation, CouchDB credential activation, and preferred user-role selection were also refined.

### 🐛 Key Bugs Fixed

- **Valid property writes could lose verifiable authority:** Provenance now accounts for inherited properties, concrete storage, and retained construction history, including bootstrap and public publication paths.

- **Bootstrap and setup actions could use the wrong authority:** Reboot mutations and model-owned actions now run through their owning roles, with typed arguments and target-instance authority preserved.

- **Transactions and state changes could be mishandled:** Settlement and acknowledgement paths gained end-to-end coverage, while state evaluation now permits reevaluation before an actual transition and nested work retains transaction ownership.

- **Received credentials and user navigation could be delayed or awkward:** Complete CouchDB credentials activate independently of account creation, and app navigation and pending-transaction access are more direct.

### 📊 Impact

Peers can verify more property history without exposing private bootstrap scaffolding, and model setup follows clearer authority boundaries. Transaction recovery and acknowledgement behavior have stronger integration coverage. ARC authors and MyContexts users also gain clearer diagnostics and more accessible workflows.

### ⚠️ Concerns

- **No pull requests were merged in this activity window:** The listed work was committed directly to currently pushed branches.

- **A reference-documentation assertion remains failing:** The commit report for the state-evaluation change notes that the PureScript build and seven targeted transaction tests passed, but the existing `adoc-colony` assertion still fails during the reference HTML build.

- **Proof-carrying authorization remains an active design area:** A design document was added to address provenance rejection when authorization queries use indexed resources; the proposed environment should be validated against those cases.

### 🎯 Focus for Next Week

- Validate proof-carrying authorization and property provenance across indexed queries, inherited properties, bootstrap history, and public-storage recovery.

- Follow up on the existing `adoc-colony` assertion and confirm the reference documentation build.

- Continue exercising bootstrap, transaction settlement, and delegated model actions through focused integration tests.
