---
applyTo: "packages/mycontexts-desktop/**"
---

# mycontexts-desktop – Copilot Instructions

Desktop work follows [`packages/mycontexts-desktop/PLAN.md`](../../packages/mycontexts-desktop/PLAN.md).
Read it before starting, including when the change itself is in another package.

- Work on the **current milestone** as a whole and continue until all its "Done when"
  items hold. Do not stop after a subtask.
- Do not start work for a later milestone, or groundwork the current one does not need.
- **When a milestone is reached, cross it off in `PLAN.md` in the same set of changes**:
  tick it, strike it through, add the date and evidence, and move "Current milestone"
  to the next one. Never cross off a milestone that is partly done or untested.
- If a change breaks a reached milestone, untick it and repair it first.
- Use only synthetic accounts and data until M6 is reached.
- **Never read, show, copy or ask for the key that signs updates, or its password.** A person runs
  `release/signing-key.mjs`, `make:release` and `publish:release`; an assistant uses `test:m9`, which has a
  key of its own. Never replace `release/updater.pub`: installed apps depend on it.
- Never start a packaged test app without its `MYCONTEXTS_TEST_DIRECTORY` and `MYCONTEXTS_TEST_KEYCHAIN`.
- `diagnostics/` holds feasibility experiments. Production code belongs outside it.
