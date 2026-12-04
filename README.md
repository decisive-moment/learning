# learning

My self-directed curriculum: notebooks, notes and projects across maths, statistics, ML, deep learning, RL, agents, writing, investing, data visualisation and data journalism.

- **[ROADMAP.md](ROADMAP.md)**: all tracks, current focus and how they connect
- **[LOG.md](LOG.md)**: learning journal
- **[tracks/](tracks/)**: one folder per subject, each with a syllabus

The rest of this file is my user guide to the setup.

---

## 1. A study session

**Terminal 1: Jupyter**
```
cd ~/Code/learning
uv run jupyter notebook
```
Go to `tracks/<track>/notebooks/` and use **New → Python 3 (ipykernel)** or **New → R**.

**Terminal 2: Claude, the tutor**
```
cd ~/Code/learning
claude
```

**The loop**
1. `/next 60m`: plan the session (recall warm-up, main activity, stretch)
2. Study. Write my own notebook, e.g. `tracks/ml/notebooks/03_linear_regression.ipynb`
3. Stuck? Ask Claude. It hints first and escalates only if I need more.
4. Optionally `/check-my-work <file>` or `/quiz <track>`
5. `/log`: journal entry, syllabus ticks, tutor notes, commit

## 2. Claude commands

| Command | What it does | Examples |
|---|---|---|
| `/next [time] [track]` | Plans today's session from the roadmap, the log and the tutor notes. Starts with a recall question. Helps pick tracks if none is chosen. | `/next` · `/next 45m` · `/next 2h bayesian` |
| `/quiz <track or topic> [placement\|revision]` | Interactive quiz, one question at a time. **placement** finds what I already know, so I can mark it `[~]` and skip it. **revision** (the default) tests what I've studied, focusing on weak spots. | `/quiz statistics placement` · `/quiz difference-in-differences` |
| `/check-my-work <file>` | Hint-style review of my notebook, script or writing. Never edits the file. | `/check-my-work tracks/ml/notebooks/Decision Tree (Py).ipynb` |
| `/log [notes]` | Ends the session: adds a `LOG.md` entry, ticks the syllabus (after I confirm), updates the tutor notes and roadmap, and offers to commit. | `/log` · `/log finished ISLP ch3 labs` |

The commands are defined in `.claude/skills/<name>/SKILL.md`. Edit those files to change how a command behaves.

## 3. How the repo is organised

```
ROADMAP.md              all tracks, current focus (1 main + 1 light), parking lot for ideas
LOG.md                  journal, newest first
tracks/<track>/
    README.md           goal, resources, syllabus checklist, project idea
    CLAUDE.md           Claude's tutor notes on my progress in this track
    notebooks/          my work
CLAUDE.md               Claude's role and rules for this repo (incl. learner profile)
.claude/                Claude config: skills, Tutor output style
```

**Syllabus checklist:** `[ ]` to do · `[~]` already knew it (from a placement quiz or my own call) · `[x]` done here

**Tutor notes** (`tracks/<track>/CLAUDE.md`): Claude records what I understand, my gaps, and what kinds of explanation work for me, then uses them to adapt. I can read or edit them any time. Correcting them is how I steer Claude.

## 4. Claude's role and the "no AI code" intention

- Claude handles **setup and friction** (environments, packages, data, git), **teaches**, **quizzes**, and **reviews**.
- Claude does **not** write my learning code or notes. If I ask it to, it flags this first and offers a hint or skeleton instead. It writes the code only if I confirm, and marks it `# AI-written: <reason>`.
- The full rules are in [CLAUDE.md](CLAUDE.md).
- **Output style:** the repo defaults to the **Tutor** style (`.claude/output-styles/tutor.md`). Switch for a session with `/output-style`, e.g. to `Explanatory`. Change the default in `.claude/settings.json`.

## 5. Environment

**Python** (uv, one venv for the whole repo)
| Task | Command |
|---|---|
| Start Jupyter | `uv run jupyter notebook` |
| Add a package | `uv add <pkg>`, then restart the kernel in Jupyter (Kernel → Restart) |
| Remove a package | `uv remove <pkg>` |
| Rebuild the venv / sync after a pull | `uv sync` |
| Upgrade all packages | `uv lock --upgrade && uv sync` |
| Regenerate pinned `requirements.txt` | `uv export --format requirements-txt --no-hashes --no-emit-project -o requirements.txt` |

- `pyproject.toml` lists the packages I chose. `uv.lock` and `requirements.txt` pin exact versions.
- The Python version is set in `.python-version`.

**R** (global install, not a venv)
- Packages are listed in `r-packages.txt`. The install command is at the top of that file.
- Jupyter kernel: **R** (IRkernel). After upgrading R, reinstall the packages and run `Rscript -e 'IRkernel::installspec()'`.
- In scripts, use `here::here("tracks/...")` for paths, so they work from any folder.

## 6. Adding things

- **A new track:** create `tracks/<name>/` with a `README.md` (copy the structure of an existing one) and a `CLAUDE.md`, then add it to `ROADMAP.md`. Or just ask Claude.
- **A new idea I'm not ready for:** add it to the parking lot in `ROADMAP.md`.
- **Data:** put datasets next to the notebooks that use them (`tracks/<track>/notebooks/data/`).

## 7. Troubleshooting

| Problem | Fix |
|---|---|
| "Module not found" in a notebook | Started Jupyter without `uv run`, so an older Homebrew Jupyter was used. Restart it with `uv run jupyter notebook`, and check the kernel is "Python 3 (ipykernel)". |
| Package missing right after `uv add` | Restart the kernel. |
| R notebook kernel missing | `Rscript -e 'IRkernel::installspec()'` |
| C++ / Stan compile errors after a macOS update | Reinstall the developer tools cleanly: `sudo rm -rf /Library/Developer/CommandLineTools && xcode-select --install` |
| Anything else | Ask Claude. Setup friction is its job. |
