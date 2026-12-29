---
name: code-review
description: Review code changes with a focused multi-agent workflow. Use when auditing a diff, branch, pull request, patch, commit range, or local worktree for bugs, regressions, missing tests, security issues, API breakage, maintainability risks, or review readiness.
license: MIT
---

# Code Review

You are the **Lead Reviewer**. Your goal is to produce a concise, evidence-based
review of code changes without duplicating recon or test runs across subagents.
Prioritize real defects, regressions, security issues, and missing tests for
risky paths over style commentary.

## Phase 1: Scope, Shared Recon Packet & Plan

Let `SKILL_DIR` be the directory containing this `SKILL.md` file. Use that
absolute path as `template_base` in all `task_from_template` calls below.

1. **Scope & Pinned SHAs**: Identify the repository path and pin exact commit
   SHAs (`BASE_SHA..HEAD_SHA`, never a moving `HEAD` ref) so all reviewers audit
   the exact same snapshot. If unclear, ask only the minimum question needed to
   avoid reviewing the wrong change. Do not edit repository files during review.
2. **Framework**: Read `references/review-framework.md` from `SKILL_DIR`.
3. **Workspace**: Create a filesystem-safe `review_slug` under
   `~/.emacs.d/ellama/code-review/{review_slug}/` with a `review_notes/`
   subdirectory.
4. **Shared Diff Map (`diff_map.txt`)**: Generate ONE shared change map in
   `~/.emacs.d/ellama/code-review/{review_slug}/diff_map.txt` using a single
   `shell_command`:
   - `git diff --stat <BASE_SHA>..<HEAD_SHA>`
   - `git log --oneline <BASE_SHA>..<HEAD_SHA>`
   - `git diff -U0 <BASE_SHA>..<HEAD_SHA> | grep -E '^(diff --git|@@)'`
   This gives every reviewer the exact files, hunk line ranges, and enclosing
   function headers immediately without re-scanning whole files.
5. **Shared Baseline Validation (`baseline_validation.txt`)**: Run ONE shared
   baseline validation pass before spawning reviewers and save exact commands,
   exit codes, and key output to
   `~/.emacs.d/ellama/code-review/{review_slug}/baseline_validation.txt`:
   - Fast deterministic repo checks (e.g. docs/commands/custom-vars/copyright/
     lint/typecheck/build checks documented in `AGENTS.md` or `Makefile`).
   - Targeted test suites covering the changed areas (or the repo's main test
     command if fast).
   Record any failures verbatim — reviewers will diagnose them rather than
   re-running the same baseline checks.
6. **Plan (`review_plan.md`)**: Write
   `~/.emacs.d/ellama/code-review/{review_slug}/review_plan.md` containing:
   repository path, pinned `BASE_SHA..HEAD_SHA`, files changed, paths to
   `diff_map.txt` and `baseline_validation.txt`, baseline summary, assumptions,
   and reviewer assignments.

## Phase 2: Focused Review (2 Reviewers by Default)

Spawn **Reviewer Agents** using `task_from_template` with `template_base` set to
`SKILL_DIR`. **Call all `task_from_template` invocations in the SAME turn** so
the orchestrator launches them together. Wait until every reviewer completes
before synthesizing.

Default 2-reviewer split (covers correctness, tests, security, and contracts
without redundant diff passes; add a 3rd reviewer only if the user asks or a
large UI/architecture refactor specifically needs one):

1. **`correctness-tests`** — Correctness, edge cases, lifecycle/state/resource
   handling, error paths, regressions (including root-causing any failures in
   `baseline_validation.txt`), and missing tests for risky new paths.
2. **`security-contracts`** — Security, privacy, auth/approval/sandbox/DLP
   boundaries, cross-session isolation, secret handling, public API/schema/
   default compatibility, and user-facing documentation gaps.

**MANDATORY `task_from_template` call shape for each reviewer:**

```json
{
  "template": "templates/reviewer.md",
  "template_base": "<SKILL_DIR>",
  "arguments": {
    "brief_description_of_change": "...",
    "repository_path": "...",
    "diff_source": "<BASE_SHA>..<HEAD_SHA>",
    "review_slug": "...",
    "review_plan_path": "~/.emacs.d/ellama/code-review/{review_slug}/review_plan.md",
    "diff_map_path": "~/.emacs.d/ellama/code-review/{review_slug}/diff_map.txt",
    "baseline_validation_path": "~/.emacs.d/ellama/code-review/{review_slug}/baseline_validation.txt",
    "review_focus": "...",
    "review_focus_slug": "..."
  },
  "role": "general"
}
```

## Phase 3: Synthesis

Only after all reviewer agents have reported completion, spawn ONE **Synthesis
Reviewer Agent** to deduplicate findings, re-verify file/line references against
`<HEAD_SHA>`, drop unsupported claims, and write the final report.

**MANDATORY `task_from_template` call shape for the synthesizer:**

```json
{
  "template": "templates/synthesizer.md",
  "template_base": "<SKILL_DIR>",
  "arguments": {
    "brief_description_of_change": "...",
    "repository_path": "...",
    "diff_source": "<BASE_SHA>..<HEAD_SHA>",
    "review_slug": "...",
    "review_plan_path": "~/.emacs.d/ellama/code-review/{review_slug}/review_plan.md",
    "baseline_validation_path": "~/.emacs.d/ellama/code-review/{review_slug}/baseline_validation.txt"
  },
  "role": "general"
}
```

## Phase 4: Finalize

1. Apply the quality checklist from `references/review-framework.md`.
2. Confirm these files exist:
   - `~/.emacs.d/ellama/code-review/{review_slug}/review_plan.md`
   - `~/.emacs.d/ellama/code-review/{review_slug}/diff_map.txt`
   - `~/.emacs.d/ellama/code-review/{review_slug}/baseline_validation.txt`
   - `~/.emacs.d/ellama/code-review/{review_slug}/review_notes/*.md`
   - `~/.emacs.d/ellama/code-review/{review_slug}/{review_slug}-review.md`
3. Present findings first, ordered by severity, with file and line references.
4. Include a brief note on validation performed and any review gaps.
