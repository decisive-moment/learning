---
name: log
description: Record the end of a study session. Adds a learning-journal entry, ticks off syllabus items, and updates the tutor notes and roadmap.
argument-hint: "[optional: a few words on what you did]"
disable-model-invocation: true
---

Wrap up the learner's study session.

Input: $ARGUMENTS (optional notes from the learner).

1. Work out what was done in this session from the conversation, the learner's notes in the arguments, and recently changed files (`git status`, `git diff --stat`). If it's unclear, ask briefly. Also ask: "What clicked? What's still fuzzy?" Use their own words in the log.
2. Add an entry at the **top** of `LOG.md` (below the header), in this format:
   ```
   ## YYYY-MM-DD: <track>: <short title>
   - Did: …
   - Clicked: …
   - Fuzzy: …
   - Next: …
   ```
   Keep it to 3–6 lines.
3. Tick off syllabus items in `tracks/<track>/README.md` that were completed (`[x]`). Show the proposed ticks and confirm them before applying.
4. Update `tracks/<track>/CLAUDE.md` with dated observations: progress, gaps, what worked. Prune anything that's now resolved.
5. Update `ROADMAP.md` if the status or current focus changed.
6. Suggest a commit message (no `Co-Authored-By` or AI attribution trailer) and offer to commit. Don't push unless asked.
