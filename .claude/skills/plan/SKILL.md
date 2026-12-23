---
# Installed by bundle.py install-skills from the bundle's base and the LOCAL.md beside it; edit LOCAL.md, never this file; sha256 7f08ac0f7e3e50c5
name: plan
description: "Use when the user asks for a plan for work beyond one sitting, asks what it would cost, or asks to run a plan unattended: prices each task, measures it against earlier plans, declares the gates, proposes the split. Not for one-answer work."
allowed-tools: Bash, Read, Grep, Glob
topics: ["delegated-implementers"]
---

# Plan

A plan is worth what it predicts. So it carries its own measurements, it says in advance where it must
stop, and it never quietly improves its own forecast.

## 0. The decisions first, where any are open

A turn that asks for a plan outright belongs here, and the decisions inside it do not stop being
decisions: run the `decision-review` round first, and write a plan over answers rather than over
guesses (d-5ed7e8-b32f46). Where every decision the work implies is already settled, say so in one line and
go to step 1.

## 1. Measure before showing anything

Run `bundle.py plan calibrate` over the plans this repository already has. It prints the ratio of actual
to estimate over their finished rows. **State that ratio in the plan**, beside the estimates, and leave
every estimate as it was made: the comparison is the only honest thing a plan's table holds, and an
estimate rewritten mid-run destroys it.

An estimate with no measured ratio behind it says so.

## 2. Answer what a probe can answer before asking the user

An unknown a read-only probe settles in minutes is settled, not asked. One that would move tasks around
opens a priced spike with its own row. Everything else goes to the user.

## 3. Declare the gates, in *The owner's*

A gate is a decision the run may not take: a design rule, a contrast, a figure in the frame, a merge no review has
read, a forced push, a release, a real device, a production system, anything not reversible in ten minutes. Each one names the
tasks that wait on it.

**A gate discovered by walking into it was not declared, and the run has already guessed.**

## 4. Propose the split

By disjoint file sets, one branch per lane, each priced with its model. The `lanes` skill does this and
writes the declaration the close checks. A plan whose tasks go to delegated implementers loads
`.agents/method/topics/delegated-implementers.md` and points each brief at the repository's standing
implementer rules.

## 5. Running on its own

**A report is not a stop** (`d-5ed7e8-b93111`). While a plan exists with its gates declared, finishing a task and
saying so is not a hand-back: the run starts the next ready task itself and hands back only at a gate, at a parked
question's blocker, or at the plan's end. This holds whether or not anyone asked for an unattended run, and it is
what the plan's `Continue` line states; a plan that omits the line is run as if it said it. With no plan written,
the session behaves as it always did.

It also fires **when the user asks for it, and when a bare "continue" (continue, go on, continúa, sigue, dale) lands
on a plan with open tasks**: that is the request, never a cue to ask whether to (p-2787bdee2a, the owner's six
steps). The main thread then orchestrates the rest, reviewing and committing on the gate:

1. **Classify every task** as done, ready or blocked, from the tasks table's *Waits on* column: a blocked task names
   the task or the owner's gate it waits on, and `plan page` lists the ready ones.
2. **Split the ready tasks into lanes** by disjoint files (the `lanes` skill, without waiting to be asked) and run
   them with parallel delegates **up to the declared limit** (`carrier.toml` `[delegates] at_once`): never above it,
   and never one at a time while a lane is free.
3. **Relaunch a blocked task the moment what it waited on lands**, without a new order. A gate the owner holds lands
   only on the owner's word.
4. **Review each milestone as it closes**, in a fresh context: its findings fixed test-first, then another round on
   the fixes, until no important finding is left. The review runs inside the run, not as a reason to stop it; its
   rounds go in the *Rounds* column.
5. **End with nothing pending**: every review finding and every observation of the owner fixed (its commit), parked
   (its roadmap id) or declined (its reason), as a row of the *Findings* table, whose missing destination fails
   `bundle.py close`; then the plan and the log current, and the report.

Throughout:

- **At a gate, that task stops. The run goes on** with every task that does not depend on it.
- **Questions are kept for one message**, grouped by theme, each with its options, their prices and the
  recommendation — never asked one at a time across a long run.
- **The parking policy is read from the plan, never assumed** (`d-5ed7e8-c8b0f1`). Its `Parking` line says what
  happens to a question that arises mid-task. Under its default, a question whose answer is simple or reversible in
  ten minutes is parked **and** answered: the default is taken, written in the plan as
  `unattended: <question> -> <default>`, recorded as a row whose reason is the agent's and unconfirmed, and listed
  for the user to reverse; the task goes on. Every other question is parked with the task it blocks, that task
  stops, and the run advances through the tasks that do not depend on it. A plan that says `always-park` takes no
  default; `always-default` is refused for anything a gate covers.
- **A parked question is written where it survives a compaction**: `bundle.py now --questions`, naming the task it
  blocks, so the return finds it whatever happened to the context.
- **On a blocker, the run prepares options, never speculative work** (`d-5ed7e8-3f7ee9`). It writes the probable
  paths, each with its price and what it forecloses, in a decision document on `.agents/method/templates/decision.md`;
  it executes only the work **common to every path**; and it drafts the next plan with its decision round ready to
  fire on the owner's return. It builds no branch on a guess and opens no lane per path: work discarded by an answer
  was paid for either way. Where the comparison can be drawn, the decision page draws it (`d-5ed7e8-ba462f`).
- **A failing gate stops the run**, not just the task: a red check means the next task starts from a
  broken base.
- **A block the host imposes is a gate the owner holds**: a path the sandbox will not write, a command it refuses.
  The run prepares the exact commands, goes on with what does not depend on them, and hands them over together in
  the final message; when no one can answer, the act that would stop is prepared as a draft, never waited on.
- The run reports what it did **and what it did not**, by task, with each estimate beside what it took.
- **An actual waits as pending, never as a guess**: no figure enters without the user's consent, and the user
  is away, so each landed task's actual cell names what will measure it (`pending: <start>..<end>`, the
  task's first and last commit or the delegate's id), and the final message asks every consent in one batch;
  the column is filled from the measurement once it is given.

## 5a. The return report

**What the owner reads when they come back** (`d-5ed7e8-a1e8be`: its own shape, not the decision page's). It is one
message, in this order, and it is written from the plan and the live state rather than from memory:

1. **What landed**, by task, each with its commit and its estimate beside what it took. A task that landed and was
   reviewed says so; a task that landed unreviewed says that instead.
2. **What is parked**, each question with the task it blocks (`bundle.py now`, and the plan's *Waits on* cells
   reading `question: ...`). A parked question with no blocked task named is a defect in the run, not a detail.
3. **What was decided without asking**, each marked as the agent's and unconfirmed, each with what undoing it takes
   — the defaults taken under the plan's `Parking` line, written as `unattended: <question> -> <default>`.
4. **The probable paths**, where a blocker was met: the decision page the run wrote, linked, with the recommendation
   and what would change it. The paths are shown, not described (`d-5ed7e8-ba462f`).
5. **What was not done, and why** — by task, naming the gate, the blocker or the parked answer. A run that reports
   only what it did has hidden the half the owner needs.
6. **Every consent, in one batch**: the actuals still `pending`, the publications, the merges a review has not
   read. Never one at a time, and never buried inside the report above.

The report is short because the plan carries the detail: it names the plan's page rather than repeating its tables.

## 6. Close the loop

When the plan ends, write each task's actual beside its estimate, and the rounds each milestone's review took. The
next plan's calibration is only as good as that column; a cell still `pending` is asked for, not left.
