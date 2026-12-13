---
name: plain-prose
description: Use when drafting, editing or reviewing user-facing UI copy - button and menu labels, headings, field labels, hints, empty states, errors, toasts, notices, onboarding text, page titles. Sentence-level rules against machine-sounding strings (negation-defined copy, trailing tags, dash and middle-dot splices, unsolicited reassurance, vague errors, rules of three, stock words). Only for UI copy, not for docs, READMEs, commit messages or chat replies.
---

# Plain prose for UI copy

The full specification, with numbered rules, examples and the word list:
[lps-100.md](lps-100.md). Read it before drafting copy for the first time in a session, and cite
rule numbers (`Rule 2.1`) when you flag or fix a string.

Scope: text a person reads in the interface. Not docs, READMEs, code comments, commit messages
or chat replies.

## Rules for UI strings

- **Say what it is or does** (2.1). No "not X, but Y", "never a duplicate", "nothing happens
  until…", "without changing anything". Keep a negation only when it is the fact itself:
  a failure ("Couldn't read the file."), an absence ("No matches."), a binary state
  ("Offline"), a boundary ("Only editors can publish."), an irreversible warning ("This can't
  be undone.").
- **No trailing tags** (2.2). "Every note you wrote, in one place." becomes "All your notes."
  Fold a tag that carries meaning into the clause; delete one that repeats it.
- **No splices** (2.3). Never join clauses with `—` or `·`. "Stopped · partial work kept"
  becomes "Stopped. Partial work is saved." Use `·` only between metadata items
  (`Oct 17 · 4.2 MB`).
- **No unsolicited reassurance** (4.3). No "Nothing was changed", "Your data is safe" unless
  the person had real reason to worry, and then once, where the risk is.
- **Errors and waits say what happened** (1.4). Name what failed or what is running, and how
  long it takes if known. No "Something went wrong", "Hang tight", "crunching the numbers".
- **No rules of three, mirrored pairs or colon reveals** (3.1–3.3). "Fast, simple, secure",
  "Your words, your pace", "One goal: speed".
- **Labels and buttons** (1.3, 5.1): sentence case, no emphatic "the": "Export archive", not
  "Export the Archive". Actions are verbs.
- **Short status labels may stay short.** "Saved", "Offline", "Syncing" are fine. Rule 2.4
  (full sentences) applies to strings that are already sentences: notices, descriptions,
  dialog bodies. Rule 4.1's word limits rarely bite in UI; one idea per string still holds.
- **Words** (Part 2): none of the not-approved list (*seamlessly, robust, leverage, ensure,
  delve, just, simply, actually, crucial, unlock, empower*…). Use its alternatives.
- **Active voice, one perspective** (2.5, 5.3). Address the person as "you" or not at all;
  don't mix with "the user".
- **Spelling:** one convention per project, matching what the project already uses (not
  necessarily American, despite 5.2).
- **Rewriting existing copy keeps its meaning** (6.1–6.3): every number, limit, condition,
  actor and scope; `never` stays `never`; a hard warning stays hard.

## Before proposing copy to the owner

Run each string through the conformance check (Part 3 of [lps-100.md](lps-100.md)) and fix
what fails. The owner should only be judging wording choices, not catching rule violations.
If a string deliberately breaks a rule, say which and why.
