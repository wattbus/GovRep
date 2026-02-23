# GovRep

A Stacks smart contract for tracking DAO governance reputation through voting rates, proposal quality scores, and quadratic impact metrics.

---

## Description

GovRep provides an on-chain reputation system for decentralized autonomous organizations. It records member participation across three dimensions — how often members vote, the quality of proposals they submit (as rated by peers), and their quadratic voting influence. These dimensions are combined into a single weighted composite score per member, enabling transparent, manipulation-resistant governance leaderboards.

---

## Features

- **Member registry** — Self-registration with display names; admin-controlled reactivation and deactivation.
- **Proposal lifecycle** — Members create time-boxed proposals; admins or oracles finalize outcomes after voting closes.
- **Quadratic voting** — Members spend limited credits to cast votes; vote influence is the square root of credits spent, capping whale dominance.
- **Peer review** — Members review finalized proposals with a 0–100 quality score; the proposer's reputation reflects the running average once minimum reviews are met.
- **Weighted reputation scores** — Composite score derived from three components: voting rate (40%), proposal quality (35%), and quadratic impact (25%).
- **Inactivity decay** — Composite scores decay 5% per ~30-day period of inactivity.
- **Oracle system** — Contract owner can designate trusted oracle principals to finalize proposals.
- **Per-member proposal cooldown** — Enforces a ~1-day cooldown between proposals per member.
- **Read-only leaderboard queries** — Leaderboard-ready breakdowns expose all score components for any member.

---

## Scoring Model

All scores are expressed in basis points (0–10000, where 10000 = 100%).

| Component | Weight | Source |
|---|---|---|
| Voting Rate | 40% | `votes-cast / eligible-votes` |
| Proposal Quality | 35% | Peer review average (0–100 scaled to 0–10000) |
| Quadratic Impact | 25% | Cumulative `sqrt(credits-spent)` across votes |

**Composite score:**