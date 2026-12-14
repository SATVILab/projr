# Ponytail vendoring

This repository vendors all seven skills from
[`DietrichGebert/ponytail`](https://github.com/DietrichGebert/ponytail/tree/4b36f09c2754e7663f93afe1ee8b79b684e59356/skills).

- Upstream commit: `4b36f09c2754e7663f93afe1ee8b79b684e59356`
- Upstream release at that commit: v5.4.0
- Copy each `skills/<name>/SKILL.md` verbatim to `.agents/skills/<name>/SKILL.md`.
- The MIT [licence](LICENSE) covers all seven skills.

Update `ponytail`, `ponytail-audit`, `ponytail-review`, `ponytail-task-to-pr`,
`ponytail-debt`, `ponytail-gain` and `ponytail-help` together. Verify each
file against the same upstream commit and update the pin above.

Default repository use is Ponytail **full** mode. Do not use **ultra** unless
the operator explicitly requests it.

## Free mode in projr

Use one of these prompts to approve the workflow once for the current task.

- `ponytail-audit free R/`
- `ponytail-review free <PR URL>`
- `ponytail-task-to-pr free <issue number, task or PR URL>`

The [repository rules](../../../AGENTS.md#ponytail-free-mode) define the
permissions. Add `local only` to keep the work off GitHub. Omit `free` for
the usual report-only audit or review and the usual task-to-PR confirmation.
