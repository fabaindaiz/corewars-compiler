---
# Installed by bundle.py install-skills from the bundle's base and the LOCAL.md beside it; edit LOCAL.md, never this file; sha256 7cb1fed6d0b93526
name: lanes
description: "Use when the user asks to split work between parallel agents or wants a plan that runs in lanes: proposes the split by disjoint file sets, prices each, writes the declaration. Not for running the check, which the close runs."
allowed-tools: Bash, Read, Grep, Glob
topics: ["delegated-implementers"]
---

# Lanes

Work splits badly when the split is improvised. Two parts that look separate turn out to write one file,
or a part is called a lane because it is a chapter of the plan rather than a branch of the repository.
This skill proposes the split and writes it down; it never runs the check, which `close` runs by itself.
A bare "continue" on a plan with open tasks is the ask: the `plan` skill's unattended run splits its ready tasks
here without waiting for another word (`plan` §5).

## 1. A lane is a branch, not a chapter

One lane is one branch written by one agent. Work the main thread does in series is **one lane**, however
many headings the plan gives it. Checking this first costs nothing and is the error seen most.

## 2. Propose by the files, not by the topic

For each candidate lane, name the files it will write, as globs. Then read them against each other:

- **Two lanes that share a glob are one lane**, unless the sharing is deliberate and narrow.
- **A deliberate overlap is declared**, not remembered: it goes in `shared` with its reason.
- **The generated release is exempt**: every lane rebuilds it, so it is never the reason to merge lanes.
- A lane whose files cannot be stated is not ready to delegate. Say so and keep it in the main thread.

## 3. Price each lane before it starts

Each lane states its model, its estimated wall time and tokens, and what waits on it. The cheapest model
the task allows. A read-only lane is cheaper than one that writes and needs no branch of its own.

**The delegate ceiling binds every agent, read-only ones included**: a reviewer launched beside the writing
lanes takes a slot like them. Where `carrier.toml [delegates] at_once` declares it, the delegate hook
(`bundle.py hook delegate`) refuses the launch that would pass it, and says the live count at each launch it
lets through; say that count as each lane starts.

## 4. Write the declaration into the plan

A fenced TOML block whose first line is `# lanes`, one table per lane:

```toml
# lanes
[main-thread]
branch = "the-working-branch"
files = ["meta/**", "sources/bundle/**"]

[notes]
branch = "task-notes"
files = ["sources/notes/**"]
shared = ["CHANGELOG.md"]
```

A lane leaves the block when it lands, so the check has nothing to say about a branch that is gone.

## 5. Hand each lane its brief, then stop

Each delegated lane gets the goal, what is already ruled out, the files to read, its scratch directory
outside the repository, and the gates it must not cross, with the standing rules every implementer
shares (`.agents/method/topics/delegated-implementers.md`, read before the first brief). Then the skill is done: `bundle.py close` runs
`lanes check` against this declaration, and reports a file outside a lane's globs or one two lanes wrote.
