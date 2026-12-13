# Plain Prose Specification for Language Models

**Specification:** LPS-100, Issue 1
**Scope:** Written English prose, exposition, instructions, headings, and short labels
**Format:** Single normative specification modeled on ASD-STE100

## About this specification

This specification defines a controlled writing standard for prose drafted or edited with language models. Language models fail in narrow, repeatable ways. Readers recognize machine prose within a few words because models default to defensive negation, trailing cadence tags, spliced punctuation, false gravity, and stock vocabulary.

Every rule in this document has a fixed number (`Rule X.Y`) so writers, editors, and automated reviewers can cite violations directly.

- **Part 1** defines the normative writing rules across six sections.
- **Part 2** defines the lexical reference of disallowed words, phrases, and approved alternatives.
- **Part 3** defines the conformance check for verifying revised text.

Examples use two labels: **Non-compliant** (violates the rule) and **Compliant** (follows the rule).

---

## Part 1: Writing rules

### Section 1: Words and diction

#### Rule 1.1: Use concrete words in place of stock vocabulary

Do not use filler adverbs, hype adjectives, or overused abstract verbs listed as **Not approved** in Part 2. Replace each word with a plain equivalent or delete it.

| Non-compliant | Compliant |
| --- | --- |
| We leverage a robust framework to seamlessly elevate the craft. | We use a tested method to improve the work. |
| Let us delve into the nuanced landscape of modern acoustics. | This chapter examines modern acoustics. |
| Simply ensure the file is saved before closing. | Save the file before closing. |

#### Rule 1.2: Use one concrete word for one concept

Name things with the plainest accurate noun. Do not substitute figurative abstractions (`lens`, `tapestry`, `anchor`, `journey`, `pillar`, `testament`) for concrete words. Use the same word each time you refer to the same concept.

| Non-compliant | Compliant |
| --- | --- |
| Viewed through the lens of reliability, the design is a testament to restraint. | Measured by reliability, the design shows restraint. |
| This chapter anchors the reader's journey through the archive. | This chapter introduces the archive. |

#### Rule 1.3: Trim emphatic definite articles in imperatives and headings

Do not insert `the` into short imperatives, titles, or headings to manufacture weight or cadence. Keep natural articles inside full declarative sentences (see Rule 2.4).

| Non-compliant | Compliant |
| --- | --- |
| Master the Track | Master track |
| Export the Archive | Export archive |
| Close the Window | Close window |
| Written for the modern reader who demands the precision of craft. | Written for readers who care about precision. |

#### Rule 1.4: Avoid vague hedging and strained warmth

State the condition, delay, or action directly. Do not pad sentences with generic hedges (`something went wrong`, `may take a moment`) or playful filler (`crunching the numbers`) when a plain statement is available.

| Non-compliant | Compliant |
| --- | --- |
| Hang tight while we crunch the numbers. This may take a moment. | Calculating totals. This usually finishes in 10 seconds. |
| Something went wrong with your request. | The server rejected the request. |

---

### Section 2: Clauses and syntax

#### Rule 2.1: Predicate positively

State what a thing is, does, or requires. Do not define a thing by what it is not (`not X, but Y`; `X, never Y`; `without changing anything`; `nothing happens until…`).

**Exception:** Keep a negation when the negation itself is the core fact. Permitted negations include a failure (`The file could not be read.`), an absence (`No entries match.`), a binary state (`Not connected.`), a boundary (`Only editors can publish.`), and an irreversible warning (`This action cannot be undone.`).

| Non-compliant | Compliant |
| --- | --- |
| Paused. It will not resume until you restart it. | Paused. Restart it to resume. |
| A live view of the original text, never a duplicate. | A live view of the original text. |
| Show this version without changing anything. | Show this version. |
| Edits that nobody has approved yet. | Edits waiting for approval. |

#### Rule 2.2: Cut trailing rhythmic adjuncts

Do not bolt a 1–6 word cadence tag onto the end of a sentence after a comma, dash, or colon. If the qualifier carries essential meaning, fold it into the main clause. If it repeats what the clause already says, delete it.

**Exception:** Keep trailing phrases that belong to genuine lists, temporal or conditional clauses (`Retry after 30 seconds.`), or units required for clarity (`Latency in milliseconds.`).

| Non-compliant | Compliant |
| --- | --- |
| Every note you wrote, in one place. | All your notes. |
| A ledger built from your records, one row per entry. | A ledger with one row per entry. |
| The door opens immediately — no key required. | The door opens automatically. |
| Ready in the folder, for you to review. | Ready to review in the folder. |

#### Rule 2.3: End sentences instead of splicing them

Do not join two independent clauses or clipped fragments with an em dash (`—`) or middle dot (`·`). Write one complete sentence or two separate sentences.

**Exception:** A single parenthetical em dash may set off an aside in long-form exposition when parentheses would be less clear. Use `·` only between discrete metadata items (`Oct 17, 2026 · 4.2 MB`), never between grammatical clauses.

| Non-compliant | Compliant |
| --- | --- |
| Waiting for you — decide below. | Waiting for your decision. |
| Stopped · partial work kept. | Stopped. Partial work is saved. |
| The rain stopped — the street stayed wet. | The rain stopped, though the street stayed wet. |

#### Rule 2.4: Keep full syntax in declarative prose

Do not drop articles (`a`, `an`, `the`) or finite verbs (`is`, `are`, `can`) to imitate telegraphic status logs. Write complete sentences in prose, notices, and descriptions.

**Exception:** Imperative headings, short action labels, and table headers follow Rule 1.3 and omit superfluous articles.

| Non-compliant | Compliant |
| --- | --- |
| Safe to leave now. | You can leave now. |
| Revision complete. | The revision is complete. |
| Override cleared. | The override is cleared. |

#### Rule 2.5: Use active voice

Name the actor who performs the action. Use passive voice only when the actor is unknown, unstated, or irrelevant to the reader's understanding.

| Non-compliant | Compliant |
| --- | --- |
| The error was caused by a missing header. | A missing header caused the error. |
| Approval must be granted before publication can proceed. | An editor must approve the draft before you publish it. |

---

### Section 3: Rhythm and cadence

#### Rule 3.1: Break mechanical rules of three

Do not group adjectives, nouns, or parallel clauses into threes for rhetorical effect. List only the actual items that belong.

| Non-compliant | Compliant |
| --- | --- |
| Fast, reliable, and effortless transcription. | Accurate transcription in real time. |
| Its rhythm, its clarity, and its grace make the essay endure. | Clear structure makes the essay endure. |

#### Rule 3.2: Eliminate symmetrical pairs

Do not write balanced twin clauses constructed for rhythm (`in your words, at your pace`; `built to last, designed to move`). State one direct thought.

| Non-compliant | Compliant |
| --- | --- |
| Read on your terms, at your pace. | Read at any pace. |
| Built for speed, crafted for accuracy. | Built for fast, accurate decoding. |

#### Rule 3.3: Avoid dramatic colon reveals

Do not introduce a punchline or short verdict with a colon (`One rule: clarity.`, `The catch: none.`). Write a plain declarative sentence.

| Non-compliant | Compliant |
| --- | --- |
| The verdict: clear. | The result is clear. |
| One goal: lower latency. | The goal is lower latency. |

#### Rule 3.4: Vary sentence length naturally

Read the paragraph aloud. Break repetitive clause patterns and flatten any sentence that sounds written for a stage rather than a page.

---

### Section 4: Sentence length and economy

#### Rule 4.1: Hold one idea per sentence

Keep sentences short enough to read in one breath:

- **Procedural sentences** (instructions): maximum **20 words**, with **one action per sentence**.
- **Descriptive sentences** (exposition): maximum **25 words**.

**Exception:** A sentence may exceed 25 words when splitting it breaks a logical condition or weakens clarity.

| Non-compliant | Compliant |
| --- | --- |
| Open the preferences file in your editor, locate the timeout setting near the top of the configuration block, change the value to 30 seconds, and then save and restart the service so the change takes effect. | Open the preferences file. Set the timeout to 30 seconds and save the file. Restart the service to apply the change. |

#### Rule 4.2: Cut throat-clearing and redundant framing

Start directly with the point. Remove opening announcements (`In this section, we will examine…`), introductory sentences that restate the heading, and closing paragraphs that merely paraphrase what precedes them.

| Non-compliant | Compliant |
| --- | --- |
| **Caching.** In this section, we will explore how caching works and why it matters for performance. Caching stores repeated reads in memory. | **Caching.** Caching stores repeated reads in memory. |

#### Rule 4.3: Cut unsolicited reassurance

Do not append soothing disclaimers answering worries the reader did not raise (`Nothing is lost.`, `Everything remains intact.`). When a genuine safeguard matters, state it once in plain words where the risk exists.

| Non-compliant | Compliant |
| --- | --- |
| You cancelled the import. Nothing was changed and your existing records remain completely safe. | You cancelled the import. |
| You declined the sign-in. Nothing was connected. | You declined the sign-in. Try again to connect the account. |

#### Rule 4.4: Apply the deletion test

Test every adjective, adverb, prepositional phrase, and subordinate clause by deleting it. If the exact meaning survives untouched, leave it out.

---

### Section 5: Headings, capitalization, and mechanics

#### Rule 5.1: Use sentence case for headings and labels

Capitalize only the first word, proper nouns, and established technical acronyms (`HTTP/3`, `PCM`, `UTF-8`).

| Non-compliant | Compliant |
| --- | --- |
| Getting Started With Plain Prose | Getting started with plain prose |
| Audio Encoding And Latency Measurements | Audio encoding and latency measurements |

#### Rule 5.2: Keep spelling conventions consistent

Use American English spelling consistently throughout a document unless an external house style requires another standard.

#### Rule 5.3: Keep perspective consistent

Address the reader directly as `you` in instructions and guides. Do not shift between first person, second person, and third person within the same passage.

| Non-compliant | Compliant |
| --- | --- |
| Once the user opens the archive, you can verify the signature. | Open the archive, then verify the signature. |

---

### Section 6: Meaning preservation

#### Rule 6.1: Preserve every factual claim

Never trade accuracy for smoothness. Every revision must retain all numbers, limits, conditions, exceptions, and consequences stated in the original text.

#### Rule 6.2: Preserve actor, scope, and strength

A revision must preserve who performs each action, what the claim covers, and how certain the claim is.

- Keep certainty exact (`never` stays `never`, `cannot` stays `cannot`, `must` stays `must`).
- Keep scope exact (`this chapter` does not widen into `the book`).
- Keep the actor exact (`you`, `the editor`, `the server`).

| Non-compliant revision | Compliant revision | Reason |
| --- | --- | --- |
| Original: `Never sends mail automatically.` / Revision: `Rarely sends mail automatically.` | `Never sends mail automatically.` | Weakens certainty (Rule 6.2) and drops a functional safety guarantee (Rule 2.1). |
| Original: `This section covers audio.` / Revision: `This manual covers audio.` | `This section covers audio.` | Widens scope. |

#### Rule 6.3: Preserve warning weight

Do not soften a hard constraint or irreversible warning into polite advice. Do not escalate a neutral fact into an alarm.

---

## Part 2: Lexical reference

Use this table like a controlled-language dictionary. Words and phrases marked **Not approved** are prohibited in the sense shown. Replace them with an approved alternative or omit them.

| Word or phrase | Status | Approved alternative | Compliant example |
| --- | --- | --- | --- |
| `actually` | Not approved (filler) | *(omit)* | The limit is 10 MB. |
| `anchor` (figurative) | Not approved | `basis`, `center`, `support`, or omit | This rule forms the basis of the review. |
| `comprehensive` | Not approved (vague) | `complete`, `full`, or state exact scope | The index lists all 42 chapters. |
| `crucial` | Not approved (filler) | `necessary`, `essential`, or state the consequence | Keep the key offline to prevent leaks. |
| `delve` / `delve into` | Not approved | `examine`, `study`, `read`, `inspect` | Chapter 3 examines packet loss. |
| `ecosystem` (figurative) | Not approved | `system`, `group`, `set of tools` | Several libraries support this format. |
| `effortlessly` | Not approved | *(omit)*, or describe the mechanism | The script formats each file automatically. |
| `elevate` (figurative) | Not approved | `improve`, `raise`, `strengthen` | Clear examples improve the specification. |
| `empower` | Not approved | `let`, `allow`, `enable`, `help` | Shortcuts let readers jump between sections. |
| `ensure` | Not approved | `make sure`, `check`, `verify`, `guarantee` | Check that the sum matches zero. |
| `ever-evolving` | Not approved | `changing`, or omit | Standards adapt as hardware changes. |
| `facilitate` | Not approved | `help`, `run`, `support`, `enable` | A short table supports quick lookup. |
| `foster` | Not approved | `encourage`, `support`, `build` | Plain headings encourage direct reading. |
| `in order to` | Not approved | `to` | Press Save to store the draft. |
| `it is important to note that` | Not approved | *(omit)* | The checksum changes when any byte changes. |
| `journey` (figurative) | Not approved | `process`, `steps`, `work` | Follow three steps to verify the release. |
| `just` | Not approved (filler) | *(omit)*; keep only for `exact`, `fair`, or `recently` | Run the check once. |
| `landscape` (figurative) | Not approved | `field`, `market`, `range` | Few tools in this field parse binary logs. |
| `lens` (figurative) | Not approved | `view`, `perspective`, `criterion` | Judge each edit by meaning first. |
| `leverage` (verb) | Not approved | `use`, `apply`, `build on` | Use the table in Part 2 to replace weak verbs. |
| `navigate` (figurative) | Not approved | `handle`, `work through`, `follow` | Follow the checklist before publishing. |
| `not X, but Y` / `X, never Y` | Not approved | State `Y` directly (Rule 2.1) | A live view of the original text. |
| `nothing happens until` | Not approved | State the trigger directly (Rule 2.1) | Restart the service to resume. |
| `nuanced` | Not approved (vague) | `subtle`, `detailed`, or state the distinction | The two clauses differ in scope. |
| `pillar` (figurative) | Not approved | `principle`, `part`, `rule` | Six sections make up Part 1. |
| `pivotal` | Not approved | `key`, `decisive`, `central` | Meaning preservation is the decisive test. |
| `powerful` | Not approved (vague) | State the concrete capability or measurement | The encoder processes 4K video at 60 fps. |
| `robust` | Not approved (vague) | `reliable`, `durable`, or state tolerance | The parser recovers from truncated frames. |
| `seamlessly` | Not approved | `automatically`, `directly`, or omit | Audio switches directly to the backup feed. |
| `simply` | Not approved (filler) | *(omit)* | Run the command from the root directory. |
| `streamline` | Not approved | `simplify`, `shorten`, `speed up` | Shorter sentences speed up reading. |
| `tapestry` (figurative) | Not approved | `mix`, `collection`, `set` | The archive holds a mix of letters and drafts. |
| `testament` (figurative) | Not approved | `proof`, `evidence`, `sign` | Low error counts are evidence of clear prose. |
| `underscore` (figurative) | Not approved | `show`, `confirm`, `stress` | The measurements confirm the estimate. |
| `unlock` (figurative) | Not approved | `open`, `enable`, `allow`, `gain` | The key opens the encrypted archive. |
| `utilize` | Not approved | `use` | Use active voice in instructions. |
| `vibrant` (figurative) | Not approved | `active`, `lively`, or omit | An active editorial team maintains the guide. |
| `without changing anything` | Not approved (filler) | *(omit)* | Preview this revision. |

---

## Part 3: Conformance check

Review a draft against these eight checks before publication. Cite the rule number when requesting a change.

| Check | Question | Rules |
| --- | --- | --- |
| 1. Diction | Are all words concrete, consistent, and free of Part 2 prohibited terms? | 1.1, 1.2, 1.4 |
| 2. Articles | Are emphatic `the`s removed from imperatives and headings while kept in prose? | 1.3, 2.4 |
| 3. Predication | Does every negation express a real failure, absence, limit, or warning? | 2.1 |
| 4. Clauses | Are trailing 1–6 word cadence tags, dash splices, and middle-dot joins removed? | 2.2, 2.3 |
| 5. Cadence | Are mechanical rules of three, balanced pairs, and dramatic colon reveals gone? | 3.1, 3.2, 3.3, 3.4 |
| 6. Economy | Does each sentence hold one idea (≤20 words procedural, ≤25 descriptive) with zero throat-clearing or unsolicited reassurance? | 4.1, 4.2, 4.3, 4.4 |
| 7. Mechanics | Are headings in sentence case with active voice, consistent spelling, and consistent perspective? | 2.5, 5.1, 5.2, 5.3 |
| 8. Meaning | Does the revised text preserve every original fact, actor, scope, certainty level, and warning weight? | 6.1, 6.2, 6.3 |
