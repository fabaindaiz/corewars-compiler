---
# Installed by bundle.py install-skills from the bundle's base and the LOCAL.md beside it; edit LOCAL.md, never this file; sha256 1659fbe5043fd766
name: close
description: Closes a working session so the next one, with no memory of this one, can continue. Use when asked to close or wrap up a session, end a phase, or leave everything ready for another agent or machine; before a push that ends a plan with no close yet, ask once whether to close first. Not for pausing with no commits, a bare commit or push, closing a device, debug session, app or dialog, or finishing selected items.
allowed-tools: Bash, Read, Edit, Write, Grep
---

# Close

A close is worth what the next session can do with it **on another machine, with no memory of
this one**. Run every step; say which ones found nothing.

## Before it starts: the pre-review

This process is long. Before its first step, one message: the important questions still open for it, at most four,
each with a recommendation, found by cheap reads only (`git status`, the hand-off, a review pending, `proposed`
decision rows), such as a review still pending or uncommitted work that is not the session's; never whether to
merge or push, which step 9 settles (`d-5ed7e8-066a00`); and, unless the human asked for this process by name or command, whether to run it in full. Asked for by
name and nothing open: start. Each answer is written where it belongs (a decision row, the roadmap, the plan) even
when the human declines the process, and goes in with the session's next commit (`d-5ed7e8-c1cf80`).

## 0. Pause is not close

A pause is not a close, and it comes in two kinds; which one is the human's words, not your guess (the
owner's ruling, 0.0.34):

- **A pause asked with time** ("pause when you can", "leave it there for today"): finish the step under way,
  start nothing new, and stop. Write what the next session needs to resume — where the work stands and what
  comes next — where it would be read, committed only where the human allows commits.
- **An immediate pause** ("stop", "pause now"): write only what is urgent — what would be lost, or what
  another reader would take for finished — and stop.

Either way, no merge and no new work until the human says to resume, and "no commits" in their words means
none. **A close never skips a review**, and never merges work a review has not read: if one is pending, say so
and stop there.

**A push or a deploy is not a close either.** When one is about to end a plan and no close has run in
this session, offer the close in one question first: the counts, the deferred findings, the device
questions and the hand-off happen nowhere else. That is the only question: the push follows the answer, whatever
it is, by step 9's rule and with no second question about it. (A rule acts
only where the action reads it: `.agents/method/prompt-context.md` §*The enforcement ladder*.)

## 1. Every part of what was asked

Re-read every message the human sent in the session: typed turns, messages sent mid-turn, and the
free text of question answers (it overrides the options). List each part as **done**, **not done**
(and why), or **changed by the human**. A part left out is the first thing the human notices.

## 2. The documents, true again

**First, what this change invalidated.** Work does not only add; it ages things.
Walk the list:

| Ask | If yes |
|---|---|
| Did a measurement recorded elsewhere just become wrong? | re-measure, or mark it superseded with the date |
| Did this settle a question that was open? | a decisions row with a `d-` id, enforcer column filled |
| Did this **unblock** something the roadmap called blocked? | change that entry's state now, while you know why |
| Did this make a rule checkable that was on rung 1? | write the check, or add it to the process area |
| Did the outside change under a research entry you relied on? | update the entry with what you verified and when |
| Did any document you did not open become false? | the *what changed → what must move* table, run properly |

- Where the repository keeps a `docs-map.toml`, run `python3 .agents/tools/bundle.py docs-drift --range
  <the session's base>..HEAD` and fix what it flags, or say why in a `docs-unchanged: <reason>` line.
- `grep` the documents for every claim the diff made false: a number, a path, a rule, a count, a
  "nothing yet". The root instruction file's map names where each kind lives.
- A new dated record (research, plan, spec) gets its folder's index row.
- `python3 .agents/tools/bundle.py prune` lists the records rules say may leave: *Done* entries two months old,
  superseded or declined decisions nothing cites, records over 600 lines. Judge each: delete what no reader needs
  (git keeps it), move a long log's old entries to an archive, and say what left in the entry. It deletes nothing.
- A rule or a settled question: a decision row with its Status and its enforcer. Run
  `python3 .agents/tools/bundle.py decisions <the decisions log>` (`docs/decisions.md` unless the root file's map
  names another): each `proposed` row is a decision for
  the human, and each `unconfirmed:` reason a fact question; ask them in the hand-off, never decide them.
- **Rulings taken during execution** (a plan's ledger) become decision rows before the plan closes, the agent as
  decider and `unconfirmed:` until the human confirms; one the human wants reversed is listed in the hand-off, not
  reversed at the close. A ruling left only in a ledger is a decision nobody will find.
- **Copy a person sees that an agent wrote** (screen text, messages, a page) stays marked *unseen* in its spec or
  plan until the owner has seen it; the hand-off lists what is still unseen.
- A proposal written this session that `bundle.py privacy` warns on is a question too: "is this
  private?", defaulting to generalise it. Only the human's yes writes `privacy-allow: <reason>`. A proposal
  cannot be edited, since its id seals its content: answering means deleting it while it is unreceived and
  writing a new one, generalised or carrying the allowance, before the next gather.

## 3. The changelog entry

Start it with `python3 .agents/tools/bundle.py new entry "<title>" --write`: a skeleton above the
newest entry, with its minted id and every field of the log's own format (the method's when the log
states none). Where the carrier file says `log_store = "machine"`, the entry goes to this machine's store,
outside the repository, and is never committed; the repository's old log stays, read as history. Replace
each comment, and beyond the format:
- **Review:** who reviewed, isolated or not, findings by severity, what was deferred.
- **Findings:** every review finding and every observation the human made this session, as a table the close reads;
  a row with no destination fails `bundle.py close` (step `findings`, p-2787bdee2a). The destination is one of
  `fixed in <commit>`, `roadmap <i-id>` (or `parked <i-id>`) or `declined: <reason>`:

  ```text
  | Finding | Severity | Destination |
  |---|---|---|
  | the parser drops a wrapped row | important | fixed in 1a2b3c4 |
  | the page is slow on a long plan | minor | roadmap i-5ed7e8-0a1b2c |
  | a label the human questioned | observation | declined: the human kept it |
  ```

  The step reads the session log and every Markdown file the range changed (a plan's ledger included), outside
  fences and `.agents/`.
- **Cards relied on**, and the checks that ran (`.agents/knowledge/INDEX.md`).
- **Rulings:** every decision taken on the human's behalf, copied from the plan's ledger.
- **Learned:** general (the harvest's) and local (where each was routed).
- **What went wrong** includes the lessons this session found false: a recorded lesson is a claim.
- **Measured:** for every plan, its estimate beside what it took (wall time, tokens, review rounds, release); a miss
  of more than about twice is a learning, and its reason goes in it.

## 4. Count, never remember

**Route each learning to its home**; a learning with no home is a learning that
dies with the context window:

| What you learned | Where it goes |
|---|---|
| A question is now settled | `decisions.md`, with a `d-` id, a Status and its enforcer |
| A number, and how you got it | the document that owns that number |
| An external fact that changed or confirmed a decision | `docs/references.md`, saying what you do differently on purpose |
| A rule a script could check | the audit script, and note the rung it moved to |
| A trap that will be hit again | the root file if it is always relevant, the area file if it is local |
| A procedure done by hand that an earlier session also did | a skill, proposed with its cost |
| Friction, hit for the second time | the roadmap's process area, with the arithmetic |
| A fact or rule only in this machine's memory or user-level file, an ignored ledger or a scratch file | the repository document that owns it; a rule also into a hook or the gate where checkable, or other machines silently revert it |
| A plan whose conditions changed | that roadmap entry's state |
| Something true only of this change | the changelog entry — and that is a complete answer, not a failure |
| Something about building software or about the method that holds with none of this repository's nouns | the changelog entry, marked as such; the harvest (`prompt-harvest.md`) writes it as a proposal in `.agents/proposals/`, for the next release. Never an edit to a note or a method document here |

- **Frictions:** for each one hit, `python3 .agents/tools/bundle.py count "<symptom>" <log>
  <ledgers>`, under several spellings of the symptom. It counts entries, not incidents: read each
  hit, read the entries it marks as word-for-word repeats (a copy counts once, a recurrence in the
  same words counts again), and write the incidents found. An entry records
  only what happened in its own span. The second incident goes to the roadmap's process section,
  priced.
- **Procedures done by hand:** the same search. The second occurrence is a proposed skill or script,
  with its cost.

- **Usage data, only as consent allows.** Run `python3 .agents/tools/bundle.py usage needs-consent`. On `ask`
  (or an error, shown), show the user the text below in their language and take the answer with `usage set`
  (level, or a category `on|off`); unanswered, store nothing and do not ask again this session. On `ok:
  <categories>`, record only the categories listed, with `usage add CATEGORY` (alone, it prints the fields and
  units): `frictions`, counts; `ablation` when it ran `usage brief`; `preferences`, a table (paraphrased, why,
  stated or inferred) confirmed row by row, shown only when listed. Then `usage show`: confirm (`usage use ID`)
  or let go each preference expiring within 7 days. Ablation: a repeat is a user message giving an
  instruction already given; a correction rejects what the agent just did. Show both counts before recording.

~~~text
Usage data stays on this machine, outside every repository and never in git. It serves to improve how
you use the tool: calibrating agent cost estimates, seeing which steps of the method cost you most, and
remembering your preferences. Choose:
1. Nothing (the default).
2. Counts only: agent costs and method frictions, no content.
3. Full: also your preferences, each shown to you before it is stored, and the on/off comparison that
   measures whether they help.
4. Choose by category.
Records are kept 90 days (a preference renews each time it is used). See them with `bundle.py usage show`,
erase with `usage forget`, change with `usage set`. Declining changes nothing else.
~~~

## 5. What lives only outside the repository

`python3 .agents/tools/bundle.py memory-diff` lists the assistant's local memories for this
repository, and which of them the repository holds nowhere. Compare those, and any scratch file, with
the repository. Anything another machine would need goes into the document that owns it; what must stay here (a
worktree, a branch not pushed, a gate to re-run) is listed as waiting on this machine in the register, only where
`meta/tracking/machines.md` already exists: `bundle.py machine --write --waits "<what waits, naming no carrier and no
path>"` (once per machine before it, `machine --mint`). Where it does not, the command refuses and the close does not
call it: the item goes in the hand-off, and whether to keep a register, which lists every carrier id the machine holds,
is the owner's. `bundle.py close` says when this machine's row is behind.

**A rule that lives only in one machine's memory or user-level file** (the assistant's global
instructions) is silently reverted on every other machine, and loses to the host's defaults even on
this one: a commit trailer the human forbade is the usual case. Move it into the repository's root
instruction file, and where it can be checked, into a hook or the gate (for that case, attribution off
in the committed project settings and a check that fails on an attribution trailer:
`.agents/method/prompt-context.md`, artifact 4, *Attribution is a setting, not a sentence*).

## 6. Devices and production

If a build went to a real device or a production system, list the open questions it can answer and
ask which to measure.

## 7. The roadmap and the hand-off

**The plan page**, where the work has a plan in the template's form (`.agents/method/templates/plan.md`): render it with
`bundle.py plan page <plan> --out <a file outside the repository>` and republish it as the plan's artifact, at a
pause as at a close; the owner may ask for it at any other time.

The roadmap: where we are, the states of the items touched, pending items, and **to continue**: the
setup another machine needs (what is not in the repository, such as local configuration, devices,
sibling repositories) and the first concrete step. Where the session log lives on this machine
(`log_store = "machine"`), the hand-off also carries the last entry's id, date and title, what was left
undone and what waits on the owner: another machine reads the last entry only there.

## 8. Ledgers travel

A plan's execution ledger holds the rulings and the task results the changelog summarises: a status table
(task, state, the commit that landed it), updated as each task lands, with a task found wrong marked and
its reason, never dropped. It is committed with the plan's work and never deleted at the end, whatever a
plan tool says, **unless the plan is kept as a working artifact**: local, outside git, removed with its
worktree. Then, before its folder goes, each kind of content moves to the record that survives it:

| In the plan | Goes to |
|---|---|
| why the change was made | the changelog entry |
| what was delivered | the work item |
| how it was verified | the pull request |
| anything deferred | a new tracker item |
| a lasting decision | the decisions log |

The rulings are read from wherever the plan kept them; never assume the plan persists.

**Worktrees and workspaces the plan made**, once their ledgers have moved as above: list those whose branch is
merged, and each plan workspace that is done; offer to remove each, in one question, and remove only what the human
says, the worktree before its branch. **When the host refuses a removal the human approved**, do not try another
command for the same effect: write the removals into one script, read it whole, guard each step (the tree is clean
before it goes, the branch is merged or its tag exists before it is deleted) and end it by listing what remains; hand
the human the one line that runs it and read the output they paste back (the `plan` skill's §5, *A block the host imposes
is a gate the owner holds*; `d-5ed7e8-066a00`).

## 9. Gate, commits, and only then the remote

- `python3 .agents/tools/bundle.py close --base <the session's base>` runs every check of this close that needs
  no judgement (verify, trailers, record ids, decisions, findings, docs-drift, local memory) in one command, and fails on
  any; it passes before the commit.
- The repository's full gate, since a close is an integration point (`prompt-context.md` §21.3), chained to the
  commit (`<gate> && git commit …`) or run by the pre-commit hook, never both, split by dependency. The
  commit runs on the gate's own exit status: never through a filter (`<gate> | tail`), or only under
  `set -o pipefail`.
- A delegate's change to a check (a filter on its output, a red run skipped, an exemption, a baseline
  or an expectation moved) is a finding the controller reviews before the commit, with the unfiltered
  red and green runs; never a fix taken on the delegate's word.
- The human's own uncommitted changes go in only when the human says so, in a commit of their own,
  as left.
- **Merging and pushing the main branch are the agent's once reviewed.** Merge into the main branch once the gate
  passes and the review protocol has read the change, as a fast-forward, unless the repository's own rule keeps
  merging for the human (`d-5ed7e8-2bb865`); from an isolated worktree, `git push origin <sha>:main` does the
  fast-forward without leaving it — it updates the remote ref only, so the local `main` stays behind until it
  is fetched where it is checked out — and leaving it first also works. **Where the human has authorised the merge
  or the push, an isolation default is not a reason to hand the command back**: a command handed back is one
  the human then finds refused by the same isolation, which is the worst of both. Push it, and every other
  branch, yourself, after the checks the push depends on have printed (`d-5ed7e8-2a5a73`). A forced push is the
  human's to approve; where the repository's own rule, the owner's settings or the machine's `push_main = "owner"`
  keep the push for the human, hand over the one command (`git push origin main`) instead.
- **The push is a step of its own**, one command, after the checks it depends on have printed: never chained
  to a check, a commit or an edit (`check && git push`). A host may refuse a command whole for one part of it,
  and then nothing in it lands; the same push alone goes through.
- **Ready for review is a state of its own.** Where the host reserves merging and closing to a person, prepare
  the evidence (gates green, the pull request's body, the summary for the work item's author), move the item
  to review, and stop. After a person approves: merge, remove the worktree before deleting its branch, close
  the item. The repository's own closing procedure, where it has one, wins.
