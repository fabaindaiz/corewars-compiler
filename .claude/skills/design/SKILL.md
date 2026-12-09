---
# Installed by bundle.py install-skills from the bundle's base and the LOCAL.md beside it; edit LOCAL.md, never this file; sha256 f10ec831840d394d
name: design
description: Use when writing or changing interface text, colour, layout, accessibility or slides; loads each part's guide first.
allowed-tools: Read, Grep, Glob, Bash, Edit, Write
topics: ["ui-copy", "visual-design", "accessibility", "talk-slides"]
---

# Design

An agent designs one string, one colour, one slide at a time, and each is plausible alone; the set is
what fails, in use, where no build sees it. The rules that keep the set consistent are in four topic
documents, and this skill loads **only the ones the task touches, before the first edit**, never all four
by default.

## 1. Read the repository's own rules first

Its design guide, tokens file, glossary, copy guide, slide conventions and the tests that enforce them win
over every topic below. Where the repository has none, say so in the report, and propose writing down the
rules the task relied on.

## 2. Load the guide for each part the task touches

| The task touches | Load |
|---|---|
| any text a person reads: a label, button, link, empty state, error, confirmation, notification, spoken description | `.agents/method/topics/ui-copy.md` |
| colour, a theme, a status marker, surfaces, spacing, type sizes, the layout of a screen, card, list, bar or button | `.agents/method/topics/visual-design.md` |
| a control, dialog, row, status message, animation or gesture; a report about reading, reaching or hearing the interface | `.agents/method/topics/accessibility.md` |
| slides for a talk, with or without speaker notes | `.agents/method/topics/talk-slides.md` |

A screen usually touches the first three. Name in the report which ones were read.

## 3. Make each rule a check, then change

Before the edit, find or write the check that holds the rule the change depends on: the glossary test,
the contrast matrix from the tokens, the sweep across sizes, languages, text scale and themes, the
slide audit. Run it on the unchanged product and see it report the case the change is for.

## 4. What the owner sees is the owner's

New or changed text, a new colour or meaning, and a visual change are batched for the owner with a
rendered view (light and dark, the narrow size, the largest text), never merged unseen. Reversible
mechanics (a token value that restores a contrast ratio) are decided and stated in one line.

## Done when

The checks for every rule the task relied on ran and pass, the rendered matrix was looked at, the
owner's batch is listed with where each item appears, and the report names what no check covered.
