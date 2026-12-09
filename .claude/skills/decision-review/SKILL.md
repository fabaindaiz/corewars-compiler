---
# Installed by bundle.py install-skills from the bundle's base and the LOCAL.md beside it; edit LOCAL.md, never this file; sha256 07292518734f19a8
name: decision-review
description: "Walks the human through the decisions of an existing spec, design or plan before anything is built: lists every decision, decides the minor ones, asks the human's one per turn with a recommendation and a price, and records the answers. Use it first, before reading the material; where the turn asks for a plan outright, `plan` takes it. Not for a new idea with nothing written, executing a plan, or a run's opening questions."
allowed-tools: Read, Grep, Glob, Bash, Edit, Write
---

# Decision review

**A turn that asks for a plan outright belongs to `plan`**, which runs this round as its own first
step; this process fires on its own where the review is what is being asked for (`d-5ed7e8-b32f46`). The
reason it runs before a plan either way is the measurement below.

The human decides best one decision at a time, each shown by example, and decides worst after the
plan has run: rulings walked after a plan was executed were mostly changed, and the plan grew an
addendum; walked before it, none was needed. So this runs **before** the plan. The rules for every
question are `.agents/method/prompt-context.md` §15; this is its decision-review mode.

## Before it starts: the pre-review

This process is long. Before its first step, one message: the important questions still open for it, at most four,
each with a recommendation, found by cheap reads only (`git status`, the hand-off, a review pending, `proposed`
decision rows), such as which material is reviewed, which decisions are minor enough to decide alone, whether to
stop early; and, unless the human asked for this process by name or command, whether to run it in full. Asked for by
name and nothing open: start. Each answer is written where it belongs (a decision row, the roadmap, the plan) even
when the human declines the process, and goes in with the session's next commit (`d-5ed7e8-c1cf80`).

## 1. Read first

Read the spec, the code it touches, the decisions log and the roadmap. Anything they answer, or that a
probe, an emulator or a throwaway spike can answer in minutes, is not a question: answer it, and say
how. A long look-up goes to a subagent while the inventory is written.

## 2. The inventory, in one message

List **every** decision the spec implies, each as a question with its options, in dependency order:
one that others depend on comes first. Tag each:

- **Theirs**: different answers give materially different work; or it is what the user sees, the
  stack, or content the human authored.
- **Yours**: a convention, already answered, or reversible in ten minutes and invisible to the user.
  Decide it now, one line each.

Show the inventory whole, with how many are theirs, and ask whether to proceed or re-tag. The human
may say "decide the minor ones"; they become yours, listed.

**A batch larger than this review's own cap is split, not squeezed.** A run of thirty decisions put
through a tool that holds fifteen had to be broken in two; the batch was the wrong size, not the cap.
Survey work finds answers get shorter and more uniform late in a long instrument, and nothing has been
measured for decisions an agent puts to a person, so the cap is held rather than argued with.

## 3. The walk: one decision per turn

Each turn has the same shape (a theme of up to four related decisions only if the human asks for
themes):

- the decision, in one sentence, in the human's language and plain words;
- two or three options, a middle ground only when it is real, each with **a concrete case at the same
  fidelity** (a sample, a sketch, a before and after, a Given/When/Then, a draft with its length), its
  price in the repository's units, and what it forecloses;
- the recommendation first, with its reason, and a reason for every other option;
- "or tell me otherwise": a free-text answer overrides the options, read literally.
- §15's review turn: three to five short blocks of prose, *review more* as one more answer, the
  assumptions shown before an irreversible decision, and the check of what will happen after a costly one.

A question about how something looks or feels gets a mockup or a throwaway prototype first. Use the
assistant's question tool when there is one, with previews for visual options.

## 4. After every answer

- **Write it down before the next question.** The row goes to the decisions log as the answer arrives,
  with the question it answered beside it, not at the end of the walk. A compaction between two questions
  keeps the answers and loses which question each one answered, so a walk recorded only at the end comes
  back as a list of verdicts nobody can attach to anything. The free text of an answer is quoted, not
  paraphrased: it overrides the options and is the part most often lost. Step 5 then confirms what is
  already written, rather than reconstructing it from memory.
- Say what the answer settled, reopened or created further down the inventory.
- An answer that contradicts an earlier one is named once, with both.
- After a long run of accepted recommendations, name the riskiest of them for a second look. **Expect that
  run.** Counted over five rounds in one owner's repositories, the human took the recommended option in
  all but about two of some fifty decisions, and every correction arrived through their free text or
  through a fact a later clean-context pass brought back — never by choosing another option. **The rate depends
  on the kind of decision** (`p-5fef1124e1`): in another carrier's five rounds on the owner's own product model
  (permissions, groups, login), the owner chose another option about one time in seven and answered several
  without an option, several times the rate on conventions and technical defaults; expect more rejections there,
  and give those decisions the fuller case. A high
  acceptance rate is **not** evidence that each row was examined, and it is **not** evidence that it was
  not: accepting a correct recommendation is what appropriate reliance looks like. So the remedy is not
  to ask less. It is to make the recommendation cheap to check — the concrete case at the same fidelity,
  the price, what it forecloses — and to force a second look where being wrong is expensive. The
  established finding is that people form a general heuristic about whether to follow a machine's
  suggestion rather than evaluating each one, and that forcing engagement reduces that, while
  explanations alone do not (Bucinca et al., CSCW 2021; Vasconcelos et al., 2023, who add that reliance
  falls as the cost of checking falls). Whether this owner's acceptance rate reflects a well-calibrated
  recommender has not been measured here.
- Change a recommendation only for a new fact, and name the fact; never because of the human's mood.

## 5. Stop, and record

Stop when the inventory is empty — each decision settled, deferred with what reopens it, or recorded as
not a decision — or when the human says stop. More than about fifteen of the human's decisions means the
scope is too big: propose splitting it. Then:

1. one screen: **decided by you** (the human), **decided for you** (by the agent), **open**;
2. wait for the human to confirm it;
3. check that every decision is in the decisions log, where step 4 wrote it as it arrived —
   `accepted <date> · <alias>` for the human's, `· agent s-…` for yours, the reason the human gave or
   `unconfirmed:` — and that the deferred ones are in the roadmap and the amendments in the spec,
   **before** any plan is written. A row the walk never wrote is written now and named as late.

## Hands off to

A plan (the repository's format, or a planning skill if one is installed); `user-walk` when a decision
is about a flow a user goes through; a throwaway prototype for what talk cannot settle. A new idea with
no spec yet goes through a brainstorming step first, then comes here.
