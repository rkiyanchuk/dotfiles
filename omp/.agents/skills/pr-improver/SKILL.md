---
name: pr-improver
description: Use to polish a PR branch with an automated reviewer→fixer loop until review is clean; minimal, in-scope fixes only.
---

# PR Improver (Trail of Bits workflow on omp)

Runs Trail of Bits' `code-improver` workflow (`workflows/improve.js`) unmodified.
`workflow-runtime.js` in this directory stands in for Claude Code's Workflow
tool: it supplies the workflow globals (`agent`, `parallel`, `phase`, `log`,
`args`, `budget`) on top of omp's eval `agent()`. The loop's ledger, scope guard,
escalation, and final-clean-review guarantees all live in `improve.js`; never
imitate them inline.

Plugin root: `~/.omp/plugins/cache/marketplaces/trailofbits/plugins/code-improver`
(omp's clone of the `trailofbits/skills` marketplace; `omp plugin marketplace
update` refreshes it). Do not install the plugin itself into omp: its own
`pr-improver` skill needs Claude Code's Workflow tool. If `workflows/improve.js`
is missing, stop and tell the user to run
`omp plugin marketplace add trailofbits/skills`.

## 1. Resolve inputs

1. Repo root: `git rev-parse --show-toplevel`. Base: user argument, else the
   default branch (`git symbolic-ref --short refs/remotes/origin/HEAD`, fallback
   `origin/main`). Refuse to run when the current branch is the base.
2. Changed files: `git diff --name-only <base>...HEAD` plus uncommitted changes.
   Empty → say so and stop.
3. Scope: each changed file's directory as `<dir>/**` (`**` only for root
   files); dedupe; drop globs covered by a parent.
4. Out dir: `$(git rev-parse --absolute-git-dir)/code-improver`, so artifacts
   never land in the tree.

## 2. Run

One `eval` cell, language `js`, `timeout: 3600`:

```js
const { runWorkflow } = await import("<this skill dir>/workflow-runtime.js")
const root = "<plugin root>"
const r = await runWorkflow({
  script: root + "/workflows/improve.js",
  args: {
    target: "<repo root>",
    reviewer: { kind: "agent", name: "reviewer", notes: NOTES },
    scope: [/* globs from step 1.3 */],
    out: "<out dir>",
    pluginRoot: root,
    maxRounds: 5,
    finalize: { version_bump: false, narration_strip: true, docs_pass: true },
    // decision: "<user's ruling, verbatim>"  — only when continuing an escalation
  },
  ompAgent: agent, ompLog: log, ompPhase: phase,
})
print(JSON.stringify(r, null, 2))
```

`NOTES` (append the user's own preferences):

> Review the working tree's changes against `<base>` as a pull request.
> Blocking (critical/major) only for: correctness bugs, security issues, missing
> tests for changed executable behavior, and clear violations of established
> best practices or this repo's own conventions. Everything else is minor/info.
> Do not flag pre-existing issues outside the diff; do not request refactors,
> new abstractions, or scope expansion. Prefer the smallest fix.

The fixer is the plugin's own `code-improver:fixer` agent (scope, git-safety,
pin, minimal-diff, no-narration contract), run as an omp `task`. Another
reviewer works too: any omp agent name, `plugin:agent` from an installed Claude
plugin, or `{kind: "skill", ...}`.

## 3. Relay the result

- `converged: true` — last action was a clean review. Report rounds,
  `open_minor_count`, `git diff --stat`, ledger path.
- `capped: true` — say **capped, NOT converged**; list `open_blocking`.
- `escalation` — relay message and finding ids; it needs a design decision.
  Re-run with `args.decision` set to the user's ruling; the ledger in `out`
  carries findings forward.
- `halted` — relay `violations`, `new_untracked_files`,
  `finalize_regressions`, and `notes`. Do not revert anything yourself.

Always surface `notes`. The loop never commits; changes stay in the tree.
