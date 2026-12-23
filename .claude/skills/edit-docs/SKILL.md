---
# Installed by bundle.py install-skills from the bundle's base and the LOCAL.md beside it; edit LOCAL.md, never this file; sha256 466f838e0a470d45
name: edit-docs
description: "Use for documentation in any direction: writing a system's documentation, refreshing one the code has outrun, or improving and formatting an existing one level by level, with the meaning kept checked by `bundle.py docs`. Not for writing code."
allowed-tools: Read, Grep, Glob, Bash, Edit, Write
topics: ["documentation"]
---

# Edit docs

**Load `.agents/method/topics/documentation.md` first**: the recipes for writing a system's
documentation and for refreshing one the code has outrun, and the cards that carry them. The levels
below are for an existing document whose meaning must survive the edit.

An editor that rewrites a document in one pass changes its meaning without noticing: a *must* becomes a
*should*, a caveat goes, a number moves. So the edit goes **level by level, top to bottom**, one reviewable
change per level, and what carries meaning is compared by a tool before and after, not by the editor's
reading of its own work (`d-5ed7e8-3a85e8`).

## Before it starts

- Read the repository's own style rules, templates and glossary first: they win over any outside guide.
- Name the files in scope and record the baseline: the commit the edit starts from.
- Ask, in one message, only what the files cannot answer: who reads them, and whether any is frozen.

## The levels, in order

0. **Inventory.** Each file's kind: a tutorial (learning by doing), a how-to (a task), a reference (facts to
   look up), an explanation (understanding), or a structured record (a decision, a spec, a changelog, a plan)
   with its template. A file that mixes kinds is noted, not yet split.
1. **Audit, read-only.** Report what is incorrect, incomplete, outdated, hard to find, or of mixed kinds. A
   content problem needs facts the editor does not have: it becomes a question for the owner, never a guess.
2. **Structure.** Heading order and hierarchy, one kind per file (move or link instead of duplicating), a
   template's missing sections added as `TODO: <who> supplies <what>`, never with invented content.
3. **Style.** The reader as *you*, active voice where the actor matters, the point first, conditions before
   the instruction, one action per step, numbered steps for a sequence, parallel list items, link text that
   says where it goes, one term for one thing, each acronym spelled out at its first use. Keep the author's voice and every quoted text as it is.
4. **Copy.** Spelling, punctuation, capitals, dates as `YYYY-MM-DD`, code font for code, names unchanged.
5. **Mechanics.** `python3 .agents/tools/bundle.py docs lint <files>`: headings, links and anchors, alt text,
   link text, whitespace. Fix what it reports; a warning may stand with its reason.
6. **Verification.** For each file, `python3 .agents/tools/bundle.py docs fingerprint --rev <baseline> <file>`.
   Every difference it prints (a normative word, a negation or quantifier, a number, code, a link, a heading, a
   record id) is either asked for by the request or reverted. Then a second reader in a fresh context gets the
   diff, not this summary, and lists each constraint, number and condition of the old text as kept, weakened,
   strengthened, dropped or added.
7. **Report.** What changed, by level; what was refused and why; the open questions; the findings not applied,
   each with its reason.

Each level is its own commit where the repository commits documentation, so one can be reverted alone.

## Never

- Change scope, a condition, the strength of an obligation, or the order of steps. If clarity seems to need it,
  ask.
- Drop a constraint, caveat, warning, exception, number or example, even a repeated one; merging two says where
  both were.
- Add a fact: a version, flag, command, behaviour, reason, date, author or link that is not in the old text,
  the repository, or a named source.
- Edit a quoted standard, licence or legal text, a generated file, verbatim output, a released changelog entry,
  or an accepted decision record (a decision is superseded, never rewritten): those get findings only.
- Change code, commands, paths, identifiers or record ids, or the case of requirement keywords, or add a
  requirement keyword (*MUST*, *SHOULD*) where the document does not define them.
- Copy text from a share-alike or unlicensed source, or use a readability score as a target.

## Done when

`docs lint` reports no problem, `docs fingerprint` shows only the differences the request asked for, the second
reader found nothing dropped or added, and the report lists every open question. Checking needs no dependency;
building or showing the documentation (a rendered site) may use one.

Restates, in its own words, rules from public style and plain-language guides (among them the Google developer
documentation style guide, CC BY 4.0) and an editing-levels model; the research behind it is recorded in the home.
