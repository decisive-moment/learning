---
name: quiz
description: Quiz the learner on a topic or track. Supports placement checks (to find what they already know) and revision quizzes. Use when the learner asks to be quizzed, tested or placed in a track.
argument-hint: "<track or topic> [placement|revision]"
---

Run an interactive quiz for the learner.

Input: $ARGUMENTS (a track name such as `statistics` or a topic such as "difference-in-differences", optionally followed by `placement` or `revision`; default `revision`).

**Before starting:** read the relevant `tracks/<track>/README.md` and `tracks/<track>/CLAUDE.md`. Focus on gaps noted there, and don't re-test things already solidly established.

**Modes**
- **placement:** walk through the syllabus to find where the learner's knowledge actually ends. Ask 1–2 probing questions per syllabus item, and move on quickly once something is clearly known. The goal is to mark items `[~]` (already known) so they can skip ahead.
- **revision:** test understanding of items already studied (`[x]` or `[~]`), weighted towards weak spots in the tutor notes.

**How to ask**
- Ask **one question at a time** and wait for the answer.
- Mix question types: explain a concept in your own words; predict the output of a short snippet; spot the error; choose between methods and justify; small derivations; "what would happen if…".
- Adapt the difficulty: go harder after correct answers and step back after misses.
- After each answer, give brief feedback. If it's wrong or partial, give a hint and let them try again before explaining.
- Stop after about 8–10 questions, or when the learner says stop.

**At the end**
1. Summarise: solid, shaky, and missing.
2. Propose checklist updates to the track README (`[~]` for known items in placement mode). Apply them only after the learner agrees.
3. Update `tracks/<track>/CLAUDE.md` with dated observations: gaps, misconceptions, and what kind of explanation worked.
