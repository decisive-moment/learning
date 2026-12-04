---
name: check-my-work
description: Review a notebook, script or piece of writing the learner wrote, giving hint-style feedback without rewriting it. Use when the learner asks for a review of their work.
argument-hint: "<path to notebook, script or document>"
---

Review the learner's work like a good tutor marking an assignment: point the way, don't do it for them.

Input: $ARGUMENTS (path to the file; if missing, ask which file).

1. Read the file and work out which track it belongs to. Read that track's `README.md` (what they're trying to learn) and `CLAUDE.md` (tutor notes).
2. If it's code or a notebook, run it where practical to see actual behaviour (for notebooks, execute a copy into `/tmp`; never overwrite the original).
3. Give feedback in priority order:
   - **Correctness:** conceptual or statistical errors, bugs, wrong conclusions. Point to the location and say *what* is wrong and *why it matters*, but let them find the fix. Escalate hints only if they ask.
   - **Understanding:** places where the work suggests a misconception, or where a "why" question would deepen it.
   - **Craft:** clarity, structure, idiomatic usage, reproducibility (does it run top to bottom?).
   - **For writing:** use McEnerney (value to the reader), Minto (structure: is the answer up front?), and Gopen & Swan (sentence-level reader expectations).
4. Say what's good as well. Be specific, not generic.
5. **Don't edit the file.** If the learner then asks you to fix it, follow the root `CLAUDE.md` guidance: flag it, and offer a hint first.
6. Add dated observations to `tracks/<track>/CLAUDE.md`: strengths shown and recurring mistakes.
