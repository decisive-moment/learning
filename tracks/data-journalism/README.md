# Data journalism: Indian elections

**Goal:** Do rigorous, readable data journalism about India's political system and elections: find and clean data, analyse it carefully, visualise it, and write it up.
**Status:** ⚪ not started · **Builds on:** [Statistics](../statistics/README.md) (especially causal inference and RDD), [Dataviz](../dataviz/README.md), [Writing](../writing/README.md)

## Resources
**Anchor paper**
- Sabyasachi Das (2023), "Democratic Backsliding in the World's Largest Democracy". It studies whether close-contest outcomes in the 2019 Lok Sabha election show statistical irregularities. Read the responses and critiques it drew as well, and judge the evidence yourself.

**Methods behind it**
- Lee (2008) on close-election regression discontinuity; Caughey & Sekhon (2011) on imbalance in close US House races
- McCrary (2008), density test for manipulation of the running variable

**Data**
- TCPD Lok Dhaba (Trivedi Centre for Political Data, Ashoka University): cleaned Indian election results: https://lokdhaba.ashoka.edu.in
- Election Commission of India: official results and statistical reports
- Lokniti-CSDS National Election Studies (survey data)
- Constituency boundary shapefiles for maps (e.g. DataMeet's maps repository)

**Context and craft**
- Prannoy Roy & Dorab Sopariwala, *The Verdict: Decoding India's Elections*
- Milan Vaishnav, *When Crime Pays*
- *The Data Journalism Handbook* (free online)
- Indian data journalism outlets for inspiration: IndiaSpend, The Hindu's data team

## Syllabus
`[ ]` to do · `[~]` already known · `[x]` done here

**The system**
- [ ] India's electoral system: first-past-the-post, Lok Sabha and Vidhan Sabhas, reserved constituencies
- [ ] Election Commission of India; the electoral process; EVMs and VVPAT
- [ ] Delimitation; parties and alliances; history of national elections

**Data skills**
- [ ] Get and clean Lok Dhaba / ECI data
- [ ] Descriptive analysis: vote share vs seat share, swing, margins, turnout
- [ ] Maps of constituency-level results

**Analysis**
- [ ] Close elections as natural experiments (RDD)
- [ ] The McCrary density test
- [ ] Read Das (2023) closely: claims, methods, robustness
- [ ] Read the critiques; list the points of agreement and disagreement
- [ ] Replicate the core analysis yourself on public data

**Journalism**
- [ ] Framing a story for a general reader (→ writing track)
- [ ] Verification, uncertainty, and fair presentation of contested findings
- [ ] Ethics of reporting on elections

## Project idea
A published-quality piece: replicate and explain the close-elections analysis for the 2019 and 2024 Lok Sabha elections, with your own charts, maps and write-up.
