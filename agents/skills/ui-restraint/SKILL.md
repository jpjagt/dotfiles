---
name: ui-restraint
description: Use for any UI work - building, changing, styling or reviewing a screen, page, component, layout or any user-facing text (labels, buttons, headings, hints, empty states, errors). Rules against LLM UI slop (unmotivated decoration, fake badges, eyebrows, purple gradients, card nesting, emoji, marketing copy, leaked implementation details) and the owner's rule that all UI copy is approved by the owner before it goes in.
---

# UI restraint

Every visual choice must orient the user, show state, or reduce friction. If it doesn't, cut it.
The test: **if a choice only exists to show that you knew how to make it, delete it.**

The source with its reasoning and examples: [llm-ui-smells.md](llm-ui-smells.md). Read it
before your first UI change in a session.

When this conflicts with another design skill or a default urge to "make it look polished",
this skill wins. Restraint is the polish.

## Copy is the owner's call

Every user-facing string is approved by the owner before it goes in: headings, labels, buttons,
placeholders, hints, empty states, errors, toasts, tooltips, alt text, page titles.

1. Before writing new or changed copy into the UI, list it in one message: where it appears,
   the proposed text, and (if not obvious) why the string needs to exist at all. Then stop and
   wait for the owner's answer.
2. Propose as few strings as possible. Often the best copy is none: a clear control needs no
   hint beside it.
3. Before listing them, use the `plain-prose` skill and run every string through its checks.
   The owner judges wording, not rule violations.
4. If structural work continues before approval, keep existing strings or put an obvious
   `TODO(copy)` marker. Never invent copy that could ship unreviewed.
5. No approval needed for: text the owner wrote out verbatim, and strings left unchanged.

## Rules

- **No unmotivated motion or effects.** No parallax, glow, blur/glass, animated gradients or
  ambient blobs. Animate only to show a state change or an in-flight process.
- **No eyebrows.** No small uppercase/monospace labels above headings (`01 // OVERVIEW`).
  Monospace is for real code, terminal output and serial numbers.
- **Badges only for exceptional state.** `Offline`, `Error`, `Syncing (3 left)`: yes.
  `Active`, `Live`, `Verified`, `System ready` on normal, permanent states: no. Never pulse a
  badge unless a background process is actually running.
- **No leaked context.** Copy speaks about the user's task, never the stack, the architecture,
  the prompt or the brief ("processed locally", "built with…"). Never turn a database field or
  server state into a label: say what it means to the person.
- **Palette from the domain.** No default indigo/violet (`#6366f1`, `#8b5cf6`), no 135°
  gradients. Neutrals with one deliberate accent; flat colour over gradient.
- **Don't swap one cliché for another.** No reflexive cream paper + editorial serif +
  JetBrains Mono + terracotta/sage either. Match the look to the medium and domain, or to a
  taste canvas if the project has one (`taste/`).
- **Structure with space and type, not boxes.** No cards in cards, no grids of identical
  bordered cards, no "fingernail" tabs on cards. Give the primary workspace the room; keep
  secondary details compact.
- **No emoji in UI.** Icons only when they add meaning, from one consistent single-weight set.
- **Plain, literal copy.** No *elevate, supercharge, unleash, seamless, empower, unlock,
  transform*, no "it's not just X, it's Y", no slogans. No hint that repeats its button; no
  instruction as a disabled button's label.

## Before saying UI work is done

Check each screen you touched against the list above, and the checklist in section 4 of
[llm-ui-smells.md](llm-ui-smells.md). Name anything you kept that looks like a smell, and why
it's motivated.
