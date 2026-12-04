# LLMs & agentic development

**Goal:** Understand how LLM applications and agents work, and build them well: from API calls to tool use, workflows, autonomous agents and evaluation.
**Status:** ⚪ not started (early Ollama notes exist) · **Builds on:** [Deep learning](../deep-learning/README.md) helps, but isn't required

## Resources
- Anthropic, "Building effective agents": https://www.anthropic.com/engineering/building-effective-agents
- Claude API docs: https://docs.claude.com, including the Claude Agent SDK and tool use
- Anthropic's courses on GitHub: https://github.com/anthropics/courses
- Model Context Protocol: https://modelcontextprotocol.io
- Ollama, for local models (your [notes](notebooks/ollama/README.md))

## Syllabus
`[ ]` to do · `[~]` already known · `[x]` done here

**Foundations**
- [~] Running local models with Ollama ([notes](notebooks/ollama/README.md))
- [ ] How LLMs work at a high level: tokens, context windows, sampling (deeper in the deep learning track)
- [ ] The Messages API: roles, system prompts, streaming
- [ ] Prompt engineering: clarity, examples, structure, chain of thought
- [ ] Structured outputs

**Building blocks**
- [ ] Tool use / function calling
- [ ] Retrieval (RAG) and context management
- [ ] Prompt caching, cost and latency

**Workflows and agents** ("Building effective agents")
- [ ] Workflows: prompt chaining, routing, parallelisation, orchestrator–workers, evaluator–optimiser
- [ ] The agent loop: when to use agents vs workflows
- [ ] Claude Agent SDK
- [ ] MCP: building and using servers
- [ ] Multi-agent patterns

**Quality**
- [ ] Evals: building test sets, LLM-as-judge, regression testing
- [ ] Failure modes, guardrails, safety

## Project idea
A research assistant agent for the data journalism track. It fetches and summarises election data and papers, with tools and evals that you write yourself.
