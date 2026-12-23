---
# Installed by bundle.py install-skills from the bundle's base and the LOCAL.md beside it; edit LOCAL.md, never this file; sha256 360cd4a8f0618253
name: brief
description: "Use when work leaves this session: a prompt or context for another agent or machine to continue it, a hand-off of unfinished work, or shipping and deploying what is finished. Not for ending a session, which is `close`."
allowed-tools: Bash, Read, Edit, Write, Grep, Glob
topics: ["delegated-implementers"]
---

# Brief

**Work that leaves this session takes everything it needs with it, or it arrives without it.** The
three ways it leaves look different and fail the same way: the receiver — an agent, a later session,
a user — only knows what was handed over, and what goes missing is never the goal. It is the scratch
directory, the price, the files someone else is writing, the check that was never run.

**One question stands in front of all three: is this finished, and what proves it?** Write three
lines before anything runs — what was asked, what of it is done, and **the check that proves it**,
named with its exit status. "It looks right" is not evidence, and a check nobody ran is not evidence.

Then take the exit the answer names:

| The answer | The exit |
|---|---|
| it continues here, with another agent | **§2, the delegate** |
| it continues elsewhere — another session, machine or repository | **§3, the hand-off** |
| it is finished and goes out | **§4, the sending** |

**If the session itself is ending, the process is `close`, not this one.** The session log, the
counted frictions, the local memory moved into the repository and the roadmap's hand-off happen
nowhere else. Say so in one line, run `close`, and come back here only for the sending.

## 1. Compose it, do not retype it

All three exits are composed by the same command, from what the session already wrote down about
itself rather than from memory at the end of a long session, which is when memory is worst:

```bash
python3 .agents/tools/bundle.py brief --task "ONE LINE"
```

It fills the plan, the branch, the files in play and the last fact actually verified **with the
command that verified it**. Those four are where a retyped hand-over goes wrong: a receiver sent to
re-derive something already settled spends its budget twice.

**If the live state is empty, write it first** (`bundle.py now --write`). The brief is only as good
as it is.

## 2. The delegate exit — it continues here

What the tool cannot know it prints as `<< ... >>`. Fill every gap, or write in its place why it is
empty:

| Gap | Why it is the session's and not the tool's |
|---|---|
| the task | What comes back, not how to get it. A brief that prescribes the method gets the method back |
| what is already settled | The receiver cannot know what this session ruled out, and will rule it out again |
| what not to change | The files another lane holds. Nothing stops a delegate from writing them |
| the scratch directory | **Outside the repository**, always, for anyone who writes or downloads |
| the price | Model, tokens and wall time, stated before launching, compared when it returns |
| what comes back | A report, a branch, a file. Unsaid, it comes back as prose that has to be re-read |

**Nothing here is checked** (`d-5ed7e8-c9ebd5`). The command never refuses an incomplete brief, so
the printed gap is the whole guard — and a gap has been filled and disregarded by a delegate at
least once. The cheapest model the task allows; a read-only receiver needs no branch. **A delegate that
will write code** also gets the repository's standing implementer rules; load
`.agents/method/topics/delegated-implementers.md` before the first such brief, and write those rules down
where the repository has none.

While it runs, this session carries its row — task, model, start, expected duration, what waits on
it — and `bundle.py now --write --delegates` keeps that row where a compaction cannot lose it.

## 3. The hand-off exit — it continues elsewhere

1. **Run the repository's gate** and show its output unfiltered. A red gate is handed off red and
   named as red; it is never hidden, filtered or explained away.
2. **Commit** under the repository's own commit rule, chained on the gate's
   tier for the moment (`<gate> && git commit …`, or a pre-commit hook that runs it, never both; the full gate
   at an integration point such as this hand-off, `prompt-context.md` §21.3), on a branch and never on the main one. Uncommitted work that is not
   this session's goes in only if the user says so, in a commit of its own, as they left it.
3. **Push the branch** as a command of its own, after the gate has printed. Never chained to a
   check, a commit or an edit: a host may refuse a command whole for one part of it, and then
   nothing in it lands.
4. **Hand over the composed brief plus three things the receiver cannot see**: **where the work
   stands** (the last task that landed, the first that did not), **what is next** (one concrete
   step), and **what waits on the user**. Nothing more — the session log, the frictions and the
   roadmap are `close`'s, and writing half of them here is worse than leaving them.
5. **Report each part of what was asked** as done, not done with its reason, or changed by the
   user. A part left out is the first thing they notice.

## 4. The sending exit — it is finished

1. **Refuse while anything is open**, and say which: a failing or unrun gate, uncommitted or
   unpushed work, a review not read, a finding deferred with no record. Fix it or hand off instead;
   nothing ships over a red check.
2. **Emulators and sandboxes unless the user named the real thing.** A real device or a production
   system is used only when they asked for that one, by name, in this session.
3. **Build and deploy, nothing more.** No refactor, no cleanup, no version bump nobody asked for,
   no fix found on the way — each of those is a separate request, listed and left.
4. **Package a version**: the version number the repository's scheme gives, the changelog entry it
   asks for, and the artifact built from the commit that was pushed, not from the working tree.
5. **Report what went out**: the version, the commit, where it went, the checks that passed, and
   what was found on the way and left. Then stop; the session's own closing is `close`.

Splitting work into lanes before any of this is `lanes`; this skill starts where that one ends.
