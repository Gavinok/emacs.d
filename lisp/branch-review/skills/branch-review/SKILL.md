---
name: branch-review
description: Prepare and iterate on code reviews (GitHub PRs or local AI-agent branches) in a per-worktree Emacs Org file (`review.org`). Use when asked to review a PR, review branch changes, prepare `review.org`, run a second review pass over `DISCUSS` / user findings, or draft review feedback.
---

# Branch & PR Review (`review.org`)

Collaborate with the user through a single per-worktree Org file at `<worktree-root>/review.org`.

## Core rules

1. **Never manage Emacs windows.** Do not split windows, switch frames, or pop buffers. Write directly to `<worktree-root>/review.org` on disk. (Calling `(branch-review-org-open "<worktree-root>")` non-interactively via `emacsclient` to bootstrap a missing `review.org` is safe — it does not change windows.)
2. **Respect authorship and TODO states:**
   - Every heading or reply you write **must** include `:BY: agent` in its `:PROPERTIES:` drawer.
   - Headings **without** `:BY: agent` belong to the user. **Never** overwrite, delete, or reword them, and **never** change user-set TODO states (`TODO`, `DISCUSS`, `ACCEPTED`, `POSTED`, `REJECTED`).
   - On follow-up passes, reply by appending a `****` sub-heading with `:BY: agent` under the finding.
3. **Ensure `/review.org` is excluded** in `.git/info/exclude` (never commit `review.org`).
4. **Validate every `Comment on:` anchor** against the diff (`gh pr diff` for PRs, `git diff <BASE>...HEAD` for local branches). Only lines on the `RIGHT` side of a diff hunk are commentable. Demote unchanged/deleted/out-of-diff references to `- Evidence:`.
5. **Stay token-efficient:**
   - **Never echo `review.org` into chat.** After writing or updating `review.org`, reply in chat with a 1–2 line summary only (e.g. `"Updated review.org: 4 findings (1 High, 2 Medium, 1 Low)."`).
   - **Filter noisy files before reading diffs:** start with `git diff --stat <BASE>...HEAD`, skip lockfiles/snapshots/generated files (`git diff <BASE>...HEAD -- . ':!*-lock.*' ':!*.lock' ':!*.snap'`), and inspect changed hunks + minimal surrounding context rather than whole files unless needed.
   - **Targeted second passes:** when the prompt already lists the `DISCUSS` / user findings, edit only those headings in `review.org` without re-reading unrelated sections.
   - **Never re-read or rewrite `#+begin_src plantuml` diagram blocks** on second passes unless a finding is about the flow they show.

## File layout

```org
#+TITLE: Review: PR #123 Short title
#+TODO: TODO DISCUSS ACCEPTED | REJECTED POSTED
#+PROPERTY: BRANCH feat/my-branch
#+PROPERTY: BASE <base-short-sha>
#+PROPERTY: HEAD <head-short-sha>
#+PROPERTY: PR 123

- PR:     [[orgit-topic:<BASE64_TOPIC_ID>][#123 Title]] ([[https://github.com/OWNER/REPO/pull/123][web]])
- Ticket: [[orgit-topic:<BASE64_TOPIC_ID>][#118 Ticket title]] ([[https://github.com/OWNER/REPO/issues/118][web]])

* Overview
* Commits
** [[orgit-rev:~/path/to/repo/::<full-sha>][<short-sha> Commit subject]]
* Tour
* Findings
** High
*** TODO 1. Problem statement (state the problem, not the fix)
:PROPERTIES:
:BY:       agent
:FILE:     path/to/file.ts
:LINE:     41
:SIDE:     RIGHT
:COMMIT:   <head-short-sha>
:ANCHOR:   exact distinctive snippet from line 41
:END:
- Comment on: [[file:path/to/file.ts::41][short label]]
- Related: [[file:path/to/other.ts::12][other label]]
- Evidence: [[orgit-blob:REPO::BASE-SHA/path/to/old.ts#88-104][old behaviour]] (removed on this branch)

#+begin_quote
Exact comment text ready to post: what happens, why it matters, and a concrete ask or question.
#+end_quote
** Medium
** Low
*** TODO 10. Commit history                                    :summary_only:
:PROPERTIES:
:BY:       agent
:END:
Squash fixup commits before merging.
** Test gaps

* Review summary                                                     :draft:
All links are pinned to commit <head-short-sha>. If the author pushes again,
line numbers in the Files changed links may shift.
```

### Tour diagrams (only when the change is about a flow, lifecycle, or branching logic)

Add **at most one** PlantUML diagram near the top of `* Tour`. Pick the type by the shape of the change; check rows in order, **first match wins**:

| Change shape | Signal in the diff | Diagram |
|---|---|---|
| Several actors across I/O boundaries | ≥2 of: HTTP endpoint, DB repo/query, queue/worker, external API/agent, callback/webhook | **sequence** |
| Lifecycle | enum/status column, status transitions, retries, expiry | **state** |
| Branching logic in one unit | ≥3 decision points (guards, validation stages, cache hit/miss, error → HTTP code mapping) in new/changed code | **activity** |
| Anything else | refactors, renames, config, docs, dependency bumps, ≤2 branches, or a short paragraph explains it just as well | **skip** |

- **Modules in one process are not actors.** A sequence diagram needs real I/O boundaries; a call chain between functions/files inside one service is an activity diagram.
- **Decisions go in activity diagrams, not state diagrams.** State diagrams are only for a status that persists and moves over time.
- **Large multi-actor PRs** may have **two** diagrams: one sequence (overview) plus one activity (the core decision function). No other pairs.
- When unsure, skip.

Rules:
- **Ground every arrow/transition/decision in code you read**; no guessed participants. Draw only the flow this branch touches, at most ~15 arrows, transitions, or decision nodes.
- **Highlight what this branch changes:** new arrows as `-[#green]>`, new states as `state X #palegreen`, new activity steps as `:step; <<#palegreen>>` (the `#color:step;` prefix form is a syntax error in PlantUML 1.2026), and a `note` on modified steps or finding locations. In activity diagrams, label early exits with their outcome (`:400 variables.*;` then `stop`). Existing context stays plain.
- Follow it with a `Source:` line of `file:` links to where each part lives.
- Do **not** run PlantUML. Emacs renders the block into `.review/` (git-excluded) and shows it inline. Always write the `#+RESULTS:` link so it displays.

```org
* Tour
#+begin_src plantuml :file .review/tour-flow.svg
@startuml
participant Verifier
participant "vc-common-service" as Svc
Verifier -> Svc : POST /verification-profiles
Svc -[#green]> Svc : validate AnonCreds query
note right : new on this branch
Svc --> Verifier : 201 Created
@enduml
#+end_src

#+RESULTS:
[[file:.review/tour-flow.svg]]

Source: [[file:src/routes/profiles.ts::42][POST handler]], [[file:src/validators/anoncreds.ts::10][query validator]]

1. Start with ...
```

Activity example (branching logic in one unit):

```org
#+begin_src plantuml :file .review/tour-flow.svg
@startuml
start
if (profile published?) then (no)
  :409 Conflict;
  stop
endif
:validate variables; <<#palegreen>>
if (variables valid?) then (no)
  :400 variables.*; <<#palegreen>>
  stop
endif
if (template cache hit?) then (no)
  :re-check + compile templates; <<#palegreen>>
  note right : finding 3
endif
:render predicates → int32; <<#palegreen>>
stop
@enduml
#+end_src

#+RESULTS:
[[file:.review/tour-flow.svg]]
```

When a PR gets two diagrams, write them to `.review/tour-sequence.svg` and `.review/tour-activity.svg`.

- For **local agent-branch reviews** (no PR): omit `#+PROPERTY: PR` and the `- PR:` list line.
- Number findings continuously across severity groups (`1.`, `2.`, …) so they can be cross-referenced.
- **Commits section (`* Commits`):** Emacs seeds one `**` `orgit-rev` heading per commit from `git log --reverse <base>..HEAD`. Keep it terse (do not summarize every commit upfront); use it only when the user asks to discuss a specific commit (append a `***` `:BY: agent` reply) or for commit-level hygiene. Actionable code issues still go in `* Findings` (do not double-report).
- **Links:**
  - Live branch code: plain `[[file:REL::LINE][descriptive label]]` (labels name the symbol/concept, not the path; ranges link to the first line).
  - Code deleted/replaced on this branch: `[[orgit-blob:REPO::BASE-SHA/REL#N-M][label]]` (`BASE-SHA` must be a SHA, not a ref name).
  - Forge topic IDs: `base64("github.com:" + REPO_NODE_ID + ":pullreq" + N)` or `":issue" + N`, where `REPO_NODE_ID` comes from `gh repo view --json id -q .id`. Always include the `(web)` link next to it.
  - Ticket discovery order: `gh pr view --json closingIssuesReferences`, then `#N` / `owner/repo#N` in the PR body, then trailing `-N` in the branch name.

## Workflows

### 0. Model check (before starting a review)
Before running an initial review pass (unless the user already confirmed the model in this session or explicitly asked to proceed), state the model you are currently running on and ask the user to confirm it is the one they want for code review (e.g. a stronger reasoning model rather than a fast default like Sonnet). Wait for confirmation or a model switch before doing the review.

### 1. Initial preparation
1. If `<worktree-root>/review.org` does not exist yet, bootstrap it without changing Emacs windows:
   ```sh
   emacsclient --eval '
   (progn
     (require '\''branch-review-org)
     (branch-review-org-open "<worktree-root>"))'
   ```
   (If `emacsclient` is unavailable, create `<worktree-root>/review.org` with the layout above and add `/review.org` to `.git/info/exclude`.)
2. Identify branch, `BASE` (merge-base / PR base), `HEAD`, and (if PR) PR metadata + existing review comments via `gh pr view` and `gh pr diff`.
3. Write `* Overview` (intent, scope, risk), `* Tour` (ordered reading guide with `file:` links, plus a diagram only if it meets the *Tour diagrams* criteria), `* Findings` (severity-grouped, diff-validated), and `* Review summary :draft:`.
4. Import relevant existing PR comments so the user doesn't duplicate them.

### 2. Second pass / answering `DISCUSS` and user findings
1. Read `<worktree-root>/review.org` in full.
2. For every `DISCUSS` finding and every user-authored finding (no `:BY: agent`):
   - Inspect the referenced code and context.
   - Append a `****` sub-heading with `:BY: agent` in its `:PROPERTIES:` drawer answering the user's question or evaluating their finding.
3. Do not modify user headings, user notes, or any TODO state.

### 3. Implementing `ACCEPTED` findings (local agent review)
1. Apply the requested fixes for each `ACCEPTED` finding.
2. Run relevant tests/linters to verify the fixes.
3. Do not revert or drop `REJECTED` findings; leave them in `review.org` so they aren't re-raised.
