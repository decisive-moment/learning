# Learning roadmap

## Current focus

Keep it to **one main track + one light track** at a time. Everything else waits in "Up next".

| Slot | Track | Started | Notes |
|---|---|---|---|
| Main | _to be decided_ | | |
| Light | _to be decided_ | | |

## All tracks

Status: 🟢 active · 🟡 paused / partly done · ⚪ not started · ✅ done

### Technical
| Track | Status | Builds on | Core resources |
|---|---|---|---|
| [Python foundations](tracks/python/README.md) | 🟡 | — | Own notebooks: basics, NumPy, pandas |
| [Linear algebra](tracks/linear-algebra/README.md) | ⚪ | — | Strang's book + MIT 18.06 |
| [Statistics, experimentation & causal inference](tracks/statistics/README.md) | 🟡 | — | Kohavi et al.; *The Effect*; *Mixtape*; *What If* |
| [Bayesian statistics & Stan](tracks/bayesian/README.md) | 🟡 | Statistics | *Statistical Rethinking*; *BDA3* |
| [Machine learning (ISLR → ESL)](tracks/ml/README.md) | 🟡 | Linear algebra, statistics | ISLP, then ESL |
| [Deep learning (autograd → transformers → JEPA)](tracks/deep-learning/README.md) | ⚪ | Linear algebra | Karpathy's *Zero to Hero*; PyTorch; papers |
| [Reinforcement learning](tracks/reinforcement-learning/README.md) | ⚪ | Deep learning helps | Sutton & Barto; Gymnasium; Rao & Jelvis |
| [LLMs & agentic development](tracks/llms-and-agents/README.md) | ⚪ | Deep learning helps | Anthropic's "Building effective agents"; Claude Agent SDK |

### Lighter / applied
| Track | Status | Builds on | Core resources |
|---|---|---|---|
| [Effective writing](tracks/writing/README.md) | ⚪ | — | McEnerney; Minto; Gopen & Swan |
| [Data visualisation & infographics](tracks/dataviz/README.md) | ⚪ | — | Wilke; Cairo; Tufte; Knaflic |
| [Investing & valuation](tracks/investing/README.md) | ⚪ | — | Damodaran |
| [Data journalism: Indian elections](tracks/data-journalism/README.md) | ⚪ | Statistics (causal), dataviz, writing | Das (2023); TCPD Lok Dhaba data |

## How the tracks connect

```
linear algebra ──► ML (ISLR/ESL) ──► deep learning ──► transformers ──► JEPA
       │                                   │
       └──────────────────────────────────►├──► reinforcement learning
                                           └──► LLMs & agents
statistics ──► bayesian
     └──► causal inference ──┐
dataviz ─────────────────────┼──► data journalism (Indian elections)
writing ─────────────────────┘    (writing also pairs with every track: write up what you learn)
investing (standalone; uses Python + writing)
```

## Parking lot

Ideas to maybe pick up later:
- 
