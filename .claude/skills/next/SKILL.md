---
# Installed by bundle.py install-skills from the bundle's base and the LOCAL.md beside it; edit LOCAL.md, never this file; sha256 ede53c63456300b8
name: next
description: Use when the user asks what to do now or next, where the session stands, or which of the method's processes fits, in any language, or types /next. Not when the task is already named.
allowed-tools: Bash, Read, Grep, Glob
---

# Next

A session that asks what to do next needs a choice it can make in one look, not the roadmap read back. So
the answer is three actions, each tied to a fact just read, and one question; the rest waits behind
*review more*. Outside §0, nothing runs until the user chooses.

## 0. A bare "continue" on a plan in course

A short "continue" with no task named, in any language (continue, go on, continúa, sigue, dale), when a plan in
course has open tasks, is not a request for three options: it is the user's request to run that plan unattended,
within its declared gates (p-2787bdee2a). Hand it to the `plan` skill's §5 at once, saying in one line which plan
and where it stands; the gates and the one batch of questions stay as §5 says. With no plan in course, or every task
done, `next` runs as below; a process in course that is not a plan (a decision walk) continues where it stood.

## 1. Read, in seconds

- **git**: the branch, its upstream (commits not pushed, behind), uncommitted changes and whose they are, a
  merge or rebase in progress. Do not fetch.
- **The hand-off**: the roadmap's *Where we are* or the repository's equivalent, and the last entry of the
  session log (`carrier.toml`'s `log`, by default `.claude/logs/agent-changelog.md`, or this machine's store when it
  says `log_store = "machine"`; on another machine, the hand-off's summary of it). Where there is none,
  say so and use git and the root file's map.
- **The checks that take seconds**: `bundle.py verify` and `install-skills --check`. Skip a slower one and say so.
- **This conversation**: a process in course (a decision walk, a plan being run) and the actions the user
  already declined.

## 2. The candidates

From the hand-off's next items and what waits on the user, the moments in `skills/README.md` (*Skills from
elsewhere, and the moment each fits*), and what the reads found: a red check, unpushed or unmerged work, a long
session with no close. A step this repository's own procedure does differently is proposed its way. A design
decision on a change that touches state, a contract, data, security or verification is proposed as: look it up in
`.agents/knowledge/INDEX.md` (or `bundle.py lookup`) and open the cards it links, then decide.

## 3. Rank

1. A process in course: continuing it is option 1, where it stands said.
2. What blocks the rest: a red check, a conflict, uncommitted work of unknown owner.
3. What waits only on the user's word.
4. The rest, cheapest first where they are worth the same.

An action the user declined in this conversation leaves the top three unless it is rank 2; then it returns
with "you declined it; it still blocks".

## 4. The answer, in this shape and the user's language

1. **Read:** one line of what was read and what was missing.
2. **Three actions**, recommended first, each one line: the action · its cost (minutes, hours, tokens) · why
   now, naming the fact from step 1 that puts it here.
3. **One question:** which one, or *review more* for every candidate by kind (continue, decide, review, close,
   release, research), each with its cost.

## 5. After the choice

The chosen action starts in its own mode (its skill, its paste box, its pre-flight). Choosing it is not
approval for what that action asks permission for. A long one runs in the background. If the user talks
about something else instead, `next` is over.
