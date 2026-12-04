---
name: next
description: Suggest what to study in this session, based on the roadmap, the learning log and the tutor notes. Use when the learner asks what to do next or starts a study session.
argument-hint: "[time available, e.g. 45m] [optional track]"
---

Plan today's study session for the learner.

Input: $ARGUMENTS (may include the time available and/or a track name; both optional).

1. Read `ROADMAP.md` (current focus) and the top 2–3 entries of `LOG.md`.
2. For the track(s) in focus, or the one named in the arguments, read `tracks/<track>/README.md` (syllabus) and `tracks/<track>/CLAUDE.md` (tutor notes).
3. If no main or light track has been chosen yet, help choose: ask a couple of questions about interest and energy, recommend a pairing, and offer to update `ROADMAP.md`.
4. Propose a session plan that fits the time available (assume ~60 minutes if not given):
   - **Warm-up (2–5 min):** one recall question on something from the last session, or a gap from the tutor notes. Ask it now and wait for the answer before going on.
   - **Main activity:** the next unchecked syllabus item(s): what to watch or read (with chapter or lecture), and what to build or derive themselves.
   - **Stretch (optional):** a small extension if time allows.
   - **Wrap-up:** remind them about `/log`.
5. Keep it short and concrete. Don't write the learner's code. If the activity involves code, describe what they should try to build, not how.
6. If something setup-related is needed (a package, data, a kernel), offer to set it up now so it doesn't interrupt the session.
