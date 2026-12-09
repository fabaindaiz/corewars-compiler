---
# Installed by bundle.py install-skills from the bundle's base and the LOCAL.md beside it; edit LOCAL.md, never this file; sha256 57424c19b6e67558
name: activate
description: "Use when the session start says a release here is not activated, one just arrived in `.agents/`, or the user asks to activate or initialize agent-guides here: `bundle.py activate`, the triage, only the owner's questions."
allowed-tools: Bash, Read, Edit, AskUserQuestion
---

# Activate

A release copied into `.agents/` is received, not yet in use: its skills are not installed, the proposals the home
received are still here, and nobody has read its changes against this repository. The session start offers the
activation while the carrier file's `activated` is behind the version held; this is what runs on the owner's yes.

## 1. What needs no judgement

```sh
python3 .agents/tools/bundle.py activate
```

It installs the skills and the subagents the release ships, prunes the received proposals, writes the surfaces the
carrier lists, sets `core.hooksPath` where `.githooks/` exists, writes the bundle's hooks into `.claude/settings.json`
beside the repository's own (the owner decided this for every carrier: `d-5ed7e8-232dd8`), verifies, and prints what is
left. A line marked
`!` is a step for the owner (a plugin to update); say it in the report, do not stop on it.

## 2. The triage

`bundle.py changelog --since <the version it names>`, then one verdict per entry against this repository, as
`.agents/method/prompt-update.md` §*The triage* defines them. Read `adapted` and `declined` in the carrier file
first: a refusal stays refused unless the release changed its reason. Where this repository's log already records
the triage of these versions, cite it and go on.

**Every change is attempted, without exception.** Each change the release brings for this repository (its hook
wiring and limits, the settings it writes, the rules it rewrites, each changelog entry) is applied or put to the
owner; none is skipped because it looks small, risky or already handled. The repository may refuse one: the refusal
goes in `declined` or `adapted` with its reason, and the report names it. A change neither applied nor refused is a
defect of the activation, not a choice.

## 3. Ask only what is the owner's

Apply every verdict that is reversible and invisible to a person using the repository's product. Gather the rest
in **one** message, each with its options, its price and the recommendation first: what a person sees, the stack,
content the owner wrote, a new optional field whose choice changes the work, or an `adapted`/`declined` entry
reversed. Nothing to ask: say so in one line.

## 4. Record and finish

A log entry (`bundle.py new entry "<title>" --write`) with every verdict and every answer; then

```sh
python3 .agents/tools/bundle.py activate --done
```

and commit through this repository's gate, the push a step of its own. If the run printed that the last harvest
is behind this repository's records, offer the harvest (`prompt-harvest.md`) as a session of its own.
