# Reinforcement learning

**Goal:** Understand RL from the foundations (Sutton & Barto), train agents in game environments, and apply RL to finance problems (Rao & Jelvis).
**Status:** ⚪ not started · **Builds on:** [Deep learning](../deep-learning/README.md) (for Part B)

## Resources
- Sutton & Barto, *Reinforcement Learning: An Introduction*, 2nd ed., free PDF
- Gymnasium (the maintained successor to OpenAI Gym, by the Farama Foundation): https://gymnasium.farama.org
- OpenAI *Spinning Up in Deep RL* (deep RL algorithms explained)
- Ashwin Rao & Tikhon Jelvis, *Foundations of Reinforcement Learning with Applications in Finance*, plus Rao's Stanford CME 241 lectures
- Setup when starting: `uv add gymnasium` (and torch). Ask Claude.

## Syllabus
`[ ]` to do · `[~]` already known · `[x]` done here

**A. Tabular RL (Sutton & Barto Part I)**
- [ ] Ch 2: Multi-armed bandits
- [ ] Ch 3: Finite MDPs, Bellman equations
- [ ] Ch 4: Dynamic programming
- [ ] Ch 5: Monte Carlo methods
- [ ] Ch 6: Temporal-difference learning (SARSA, Q-learning)
- [ ] Ch 7: n-step bootstrapping
- [ ] Ch 8: Planning and learning (Dyna)

**B. Function approximation and deep RL**
- [ ] S&B ch 9–11: Value function approximation; on- and off-policy methods
- [ ] S&B ch 13: Policy gradient methods
- [ ] DQN on a Gymnasium environment (CartPole, then Atari)
- [ ] Actor-critic, PPO

**C. RL in finance (Rao & Jelvis)**
- [ ] MDP formulation of financial problems; utility theory
- [ ] Dynamic asset allocation (Merton's problem)
- [ ] Derivatives pricing and hedging; optimal exercise of American options
- [ ] Optimal order execution; market making

## Project idea
1. An agent that learns a video game in Gymnasium (from tabular to DQN).
2. An RL solution to one finance problem from Rao & Jelvis, compared with the analytical solution where one exists.
