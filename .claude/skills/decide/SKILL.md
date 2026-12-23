---
# Installed by bundle.py install-skills from the bundle's base and the LOCAL.md beside it; edit LOCAL.md, never this file; sha256 197d00695141c7d4
name: decide
description: "Use when a decision must be put to a person and prose is the worst way to take it: options that can be drawn, figures, a before and after. It renders the decision page, shows it, then asks. Not an existing spec's (`decision-review`)."
allowed-tools: Read, Grep, Glob, Bash, Edit, Write
---

# Decide

**A decision that can be shown is shown, never only described** (`d-5ed7e8-ba462f`, principle 15). This process
exists because the alternative is a person reading three paragraphs of prose and choosing whichever option was
described more confidently — which means the agent's preference decided, under the appearance of a question.

## 0. Is this a question at all

Not every decision is the person's. Before anything else:

- **Reversible in ten minutes, invisible to the person, or already answered in the repository?** Decide it, say so
  in one line, and stop. This process is for what is genuinely theirs.
- **Settled by a probe, a spike or a measurement?** Measure it. A decision answered by a number was never a
  question, and a premise overturned by a measurement is reported at once rather than carried into the options.
- **One of several decisions already written in a spec or a plan?** That is `decision-review`, which walks them one
  per turn. Come back here only for the one that needs to be seen.

## 1. Gather the context before writing a word of it

The page is only as good as what it rests on. Find, in this order and stopping at whatever answers it:

1. **What is already decided**: the decisions log, the roadmap, the repository's own rules. A decision that
   contradicts an accepted one is named as such in the page, not quietly taken.
2. **What can be counted**: the figures the decision turns on, measured rather than estimated where a read-only
   script can do it in minutes. An estimate says it is one, and says on what basis.
3. **What can be seen**: the current screen, the current output, the current file — whatever the "before" of a
   before-and-after actually is.

What cannot be established is written in the page as not established. A decision taken on a figure nobody measured
is worse than one taken on none, because it looks settled.

## 2. Write it to the template

`.agents/method/templates/decision.md`, whose sections are fixed. Its rules, which the renderer enforces:

- **The plain paragraph leads.** A person who reads nothing else still understands what is being chosen, why now,
  and what changes the moment it is answered. No ids, no paths, no jargon.
- **The recommendation comes second, with the one thing that would change it.** Four options and no opinion is the
  work, undone.
- **Two or three options, each shown at the same fidelity as its rivals**, each with its before and after, its
  price in the repository's own units, what it forecloses, and what undoing it costs. A vivid case for one option
  only is a nudge, and the renderer cannot catch it: you can.
- **A criterion that does not separate the options is dropped**, not padded to fill the table.
- **A weight nobody set says `unweighted`.** Inventing weights invents the answer.

## 3. Render it, and look at it

```bash
python3 .agents/tools/bundle.py decide page DECISION.md --out "$TMPDIR/decision.html"
```

It refuses a missing section, a single option and a template placeholder, and writes nothing while any of those
stands. Keep the page outside the repository.

**Then read the page yourself before showing it.** The figures are drawn against the largest in their column, so a
column mixing units draws nonsense; the recommended option is marked by matching the recommendation's words, so a
recommendation that names no option marks none.

## 4. Show it, then ask

The page goes to the person **before** the question, never after it and never instead of it. Publishing it outside
the machine is the owner's to allow, each time, because publishing sends content off the machine; the file itself
needs no permission.

Then ask, as principle 15 says: one message, the recommendation first, each option priced, and *review more* among
the answers. The page carries the detail, so the question itself stays short — it names the choice and points at
the page, rather than repeating it in prose.

## 5. Record the answer where it belongs

The answer is written as it arrives, not at the end: a row in the decisions log with what was chosen, **what it was
chosen over**, and the reason in the person's own words; the decision document's state line answered with that
row's id; and the page re-rendered so it shows the decision as taken. A decision page left showing an open question
after it was answered is how a settled thing gets re-litigated.

Where the answer unblocks work, start that work. An answered decision is not a stopping point.
