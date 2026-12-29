# Weekly Progress Report – 2026-12-29

### 🎯 Top Achievements

- **More flexible tables:** Model authors can hide column headings, including in pinned and recent contexts, for a cleaner interface ([change](https://github.com/joopringelberg/perspectives-monorepo/commit/2c11921da0db546dacf2c10b8430cb6de0677b53)).
- **Better Stadskamers administration:** Administrators can manage employees and remove reference-table values; the Uitstroom table now points to the correct data ([change](https://github.com/joopringelberg/perspectives-monorepo/commit/01640cc3ef273ee6ebcefcc8cd61c5d587bc203a)).
- **Desktop research preserved:** A research branch adds an experimental desktop shell and diagnostics for storage, communication and identity. Standalone startup remains deliberately blocked ([change](https://github.com/joopringelberg/perspectives-monorepo/commit/66781e59a3017abb1e14ee75baf7858ddf9bba07)).
- **Recovery safeguards explored:** Branch-only work rejects failed flushes and incomplete backup replication, adds recovery lifecycle markers, and tests synchronization-store snapshots ([flush](https://github.com/joopringelberg/perspectives-monorepo/commit/8f12a6b56d5ae00da8cfdc2ea164d14de78d540f), [replication](https://github.com/joopringelberg/perspectives-monorepo/commit/f0f429387e8035c400ea3a408ab174a96f663e1b), [lifecycle](https://github.com/joopringelberg/perspectives-monorepo/commit/fa6d31ecb7433c5ac33d8f864d1ceb320f6a6a67), [tests](https://github.com/joopringelberg/perspectives-monorepo/commit/e3557b4cf8fbe1fcf51d4047f2d0a55d88376717)).

### 🐛 Key Bugs Fixed

- **Hidden creation controls:** Accordions open for newly created items and creation menus, making the resulting forms accessible ([change](https://github.com/joopringelberg/perspectives-monorepo/commit/3fcebe9cf9444cba3e8fbe961a7c5be37584f21e)).
- **Older name changes rejected:** A temporary permission restoration lets installations accept older first- and last-name changes ([change](https://github.com/joopringelberg/perspectives-monorepo/commit/52f48148c0ac8607fa244738a2e3b29d9ccc6ca7)).
- **Opaque quarantine warnings:** Warnings now attempt to show readable subject and property names, with an identifier fallback ([change](https://github.com/joopringelberg/perspectives-monorepo/commit/90e99576212adf23bfbd64e4beb3eb69e5630756)).

### 📊 Impact

Delivered changes make everyday tables and Stadskamers administration easier to use and help users understand synchronization problems. Desktop and recovery work reduces uncertainty about future capabilities, but remains research rather than a deployable solution.

### ⚠️ Concerns

- **Recovery is not yet safe to deploy:** The research branch still lacks a consistent offline snapshot boundary and a completed peer-reconciliation protocol; its desktop recovery prototype is disconnected from runtime startup.
- **Temporary permissions:** Restored name-change rights are a compatibility measure and need review before removal.

### 🎯 Focus for Next Week

- Continue validating a consistent backup and restore boundary, including reconciliation of synchronization state and peers.
- Address the documented desktop safety gates before connecting the prototype to real installations.
- Review the temporary name-change compatibility permissions and their impact on older installations.
