# Mechanism Design and Market Design: A 16-Week Graduate Self-Study Curriculum

**Audience:** Someone with an MSc in applied economics; assumes intermediate/advanced microeconomics, probability, and econometrics.  
**Pace:** 7–9 hours per week (approximately 125 hours over 16 weeks).  
**Primary deliverables:** A mathematical problem notebook, a collection of reproducible Python/R simulations, four checkpoint memos, and a final market-design research brief.  
**Companion:** `mechanism_market_design_companion_guide.md`. The sections numbered G01–G16 match the weeks below.  
**Resource review:** Links and openly accessible landing pages checked in November 2026; access policies can change.

## What you will learn

At the end of 16 weeks, you should be able to (1) formulate private-information allocation problems; (2) establish incentive and participation conditions; (3) derive and critique standard auction mechanisms; (4) analyze matching and assignment algorithms, including proofs of stability and incentive properties; (5) identify the effects of priorities, capacity constraints, information, and computational complexity; and (6) evaluate a redesigned market using simulated or appropriately sourced data, with attention to welfare, fairness, implementation, and strategic behavior.

This is **not** an introductory game theory or economics class. The first two weeks are a rapid diagnostic and formalization. If you can already derive a Bayes–Nash equilibrium and explain incentive compatibility, allocate more time to the proof and computational tasks. The capstone is threaded through the semester so week 16 is synthesis, not a last-minute start.

## Resource library and access notes

**The core is free and does not require MOOC enrollment.** Course pages link to the materials and, where relevant, to separate freely accessible YouTube recordings. A few books are open manuscripts subject to their authors' conditions, not necessarily openly licensed for redistribution.

| ID | Resource and best use | Access / caveat |
|---|---|---|
| **M** | [MIT OCW 14.124, *Microeconomic Theory IV* — study materials](https://ocw.mit.edu/courses/14-124-microeconomic-theory-iv-spring-2017/pages/study-materials/), and [lecture notes](https://ocw.mit.edu/courses/14-124-microeconomic-theory-iv-spring-2017/pages/lecture-notes/). Screening, revelation principle, efficient and optimal mechanisms, exercises. | Free notes/problem sets/solutions. **The course is broadly information and contract theory, not exclusively mechanism design**; concentrate on its mechanism-design and screening sections. |
| **C** | [Peter Cramton, *Auctions and Market Design*](https://cramton.umd.edu/auctions-and-market-design/). Real-world applications, long-form auctions/market-design lectures, introductory economic-engineering lectures. | Free archived lecture videos and slides; **not a live course**. Select parts of long lectures to fit the study budget. |
| **R** | [Tim Roughgarden, lecture notes](https://theory.stanford.edu/~tim/notes.html) and [video courses](https://theory.stanford.edu/~tim/videos.html), especially CS364A and selected CS364B lectures. | Free notes and prerecorded videos; mathematical/computational rigor. Lecture numbers used below refer to CS364A unless stated otherwise. |
| **S** | [Tayfun Sönmez, mini-courses on matching and minimalist market design](https://www.tayfunsonmez.net/mini-course/). Slides and selected videos on school choice, kidney exchange, house allocation, contracts, branching, and affirmative action. | Free slides; **not all individual lectures have videos**. |
| **CT** | [Cornell Tech, *Networks and Markets* (Spring 2026) lectures](https://networksmarketscornelltech.github.io/Spring2026/lectures/) and [homeworks](https://networksmarketscornelltech.github.io/Spring2026/assignments/). Cases and practice. | Public lecture materials and assignments; private course systems are not needed for this plan. |
| **EK** | [Easley & Kleinberg, *Networks, Crowds, and Markets*](https://www.cs.cornell.edu/home/kleinber/networks-book/). Ch. 6 (games), 9 (auctions), 10 (matching/prices), 15 (sponsored search), 17 (network effects), 23 (voting). | Complete free **prepublication draft** on authors' website; introductory exposition for intuition and examples. |
| **SL** | [Shoham & Leyton-Brown, *Multiagent Systems*](https://www.masfoundations.org/download.html). Game theory, social choice, auctions, and mechanisms. | Free author/publisher-provided eBook **for screen viewing**; follow the site's conditions and link to its page instead of redistributing the PDF. |
| **H** | [Jason Hartline, *Mechanism Design and Approximation*](https://jasonhartline.com/MDnA/). Graduate-level payment rules, auctions, optimization and approximations. | Chapters 1–8 manuscript free **for personal use**, with author-imposed reuse restrictions. |
| **P** | [MIT OCW 14.147, *Topics in Game Theory* (Parag Pathak)](https://ocw.mit.edu/courses/14-147-topics-in-game-theory-fall-2009/). Graduate reading maps and assignments for market design. | Free course outline and written assignments; do not assume a complete video series. |
| **I** | [Kominers, Teytelboym & Crawford, *An Invitation to Market Design* (2017 preprint)](https://www.scottkom.com/assets/articles/Kominers_Teytelboym_Crawford_Invitation_to_Market_Design.pdf). Institutional-design overview and case studies. | Author-hosted free scholarly preprint. |
| **MOOC** | [*Game Theory II: Advanced Applications* (Coursera)](https://www.coursera.org/learn/game-theory-2). Social choice, mechanism design, VCG and auctions. | **Optional only**: access/pricing is account-dependent, and a free audit should not be assumed. Everything required below has a free alternative. |
| **AGT** | Nisan, Roughgarden, Tardos & Vazirani (eds.), *Algorithmic Game Theory*. | An optional library/reference book, **not required**: availability of complete authorized free copies may vary. Use R and H for free core reading. |

**How to find a reading:** The resource ID plus a named section/lecture tells you exactly what to look for. For long pages, search the page for the quoted title. For each week, use the companion explanation first when lecture notation differs across instructors.

## Recommended weekly workflow (7–9 hours)

1. **Prepare (45 minutes):** Read that week's companion guide section and write the precise objective, information structure, allocation and payment conventions, and assumptions on one page.
2. **Learn (2–2.5 hours):** Watch selected lecture segments or study the notes. Pause to rederive each displayed equality or proposition. Do not attempt to watch every assigned multi-hour C lecture in full.
3. **Deep read (1–1.5 hours):** Work the cited chapter/section or a research application.
4. **Problems (1.5–2 hours):** Derive the core exercise without looking at solutions; compare with the guide and source notes afterward.
5. **Implementation (1.5–2 hours):** Write a small simulation, unit tests, or a concise analytical notebook.
6. **Reflect (20–30 minutes):** Record one important assumption, one failure mode, and one potential application.

**R or Python?** Either is fine. For Python use `numpy`, `pandas`, `matplotlib`, `scipy`, and optionally `networkx`; for R use base R, `dplyr`, `ggplot2`, and suitable graph/optimization packages. All tasks can be done with free tools. Use seeded random-number generation, save your scripts, and include a README identifying assumptions.

**Mathematical conventions:** Utilities are quasi-linear when specified; values are private unless the problem says otherwise; negative payments mean a transfer to the agent. Distinguish **dominant-strategy IC**, **Bayesian IC**, **ex post IR**, **interim IR**, **efficiency**, **stability**, and **budget balance**; these are different criteria. Mathematical expressions use paired display-LaTeX delimiters so the curriculum and companion can render on Markdown platforms that support mathematical notation.

---

## Mathematical milestones at a glance

As you progress, be able to explain and derive—not merely memorize—these benchmark relationships. Each is valid only with the assumptions detailed in the companion guide.

**Welfare benchmark, before considering strategic reports (G01):**

$$
x^*(\theta)\in\arg\max_{x\in\mathcal X}\sum_i v_i(x,\theta_i).
$$

**Single-parameter incentive-compatible payment identity (G04):**

$$
p(v)=vq(v)-\int_0^v q(t)\,dt-U(0).
$$

**VCG pivot payment (G05):**

$$
p_i=\max_{x\in\mathcal X_{-i}}\sum_{j\ne i}v_j(x)-\sum_{j\ne i}v_j(x^*).
$$

**First-price equilibrium for independent uniform private values (G06):**

$$
b(v)=\frac{n-1}{n}v.
$$

**A constrained maximum-weight kidney-exchange cycle packing (G12):**

$$
\max_{z}\sum_{k\in\mathcal C}w_k z_k
\quad\text{subject to}\quad
\sum_{k:\,i\in k} z_k\leq 1,\quad z_k\in\{0,1\}.
$$

**Paired simulated treatment-rule comparison (G16):**

$$
\widehat{\Delta}=\frac1K\sum_{k=1}^{K}
\left[Y_k(\mathrm{DA})-Y_k(\mathrm{Boston})\right].
$$

---

## Module I — Strategic foundations and mechanism design (Weeks 1–5)

### Week 1 — The market-designer's problem and strategic foundations

**Question:** What exactly can an institutional designer choose, and how does strategic response change the outcome?

**Concepts:** Players, action spaces, types, payoffs, information, welfare criterion, feasibility, Nash versus Bayes–Nash equilibrium, rules versus outcomes, positive versus normative analysis. Be precise about whether an allocation has money, capacities, priorities, or externalities.

**Resources:** I (read entire preprint selectively, prioritizing the three case studies); C, *Economic Engineering* Lecture 1 or *Auctions and Market Design* Lecture 1 (introductory selections); R, CS364A Lecture 1; EK Ch. 6 as a quick refresher.

**Theory problem:** Specify the players, private information, feasible allocations, incentives, and welfare measure in each of (a) an online advertising auction, (b) a school assignment system, and (c) kidney exchange. Explain why simply selecting the welfare-maximizing allocation is not enough without considering messages or behavior.

**Practical exercise:** Make a one-page institutional design canvas for a market you care about: participants, scarcity, information, existing rules, failure, counterfactual rule, welfare/equity measures, and implementation constraints.

**Deliverable / exit test:** 1–2 page design canvas; differentiate *allocative rule*, *behavioral equilibrium*, and *realized outcome* without relying on jargon. Guide: **G01**.

### Week 2 — Bayesian games and private information

**Question:** How do strategies change when agents privately know their valuations or costs?

**Concepts:** Type space, independent private values, beliefs, Bayes–Nash equilibrium, interim expected utility, best responses, conditional expectations, ex ante versus interim evaluation. Review order statistics for uniform and nonuniform valuations.

**Resources:** M, Lecture Notes §3.1 on Bayes–Nash and revelation; R, CS364A Lectures 1–2; SL's sections on Bayesian games; C, Lecture 2 on auctions and bargaining (selections).

**Theory problem:** In the standard symmetric independent-private-values first-price auction with two risk-neutral bidders whose types are uniform on the unit interval, conjecture a linear bidding function and check its best-response optimality. Compare with truthful bidding in a second-price auction.

**Practical exercise:** Simulate one million pairs of independent uniform values, record the largest and second-largest order statistics, and compare Monte Carlo estimates to analytical expectations. Reduce the sample to 10,000 if necessary.

**Deliverable / exit test:** One notebook and a short explanation of **why Bayesian best response conditions integrate over opponents' types**. Guide: **G02**.

### Week 3 — Direct mechanisms, IC, IR, and the revelation principle

**Question:** When can truthful reporting be the equilibrium of a direct mechanism?

**Concepts:** Message versus type, direct and indirect mechanisms, dominant-strategy incentive compatibility (DSIC), Bayesian incentive compatibility (BIC), ex post/interim/ex ante individual rationality (IR), designer's objective, revenue, and budget balance. Understand the revelation principle's equilibrium-dependent scope; it is not a blanket assertion that every institution induces truth-telling.

**Resources:** M, Study Materials §1 and Lecture Notes §3.1; R, CS364A Lecture 2; Coursera MOOC, modules on mechanism design **only if independently available**.

**Theory problem:** Express DSIC and BIC constraints for a two-type, one-agent allocation-and-transfer mechanism. For a candidate direct mechanism, enumerate all truthful-versus-misreport payoff comparisons and check IR separately.

**Practical exercise:** Implement an `ic_checker(types, allocations, payments, values)` enumerator for finite type spaces; make one DSIC example and one counterexample.

**Deliverable / exit test:** A one-page distinction matrix of DSIC, BIC, IR, and budget balance, with a numerical example. Guide: **G03**.

### Week 4 — Single-parameter environments and payment identities

**Question:** Which allocation rules can be implemented truthfully, and which payment rules support them?

**Concepts:** Allocation probability, monotonicity, envelope theorem, incentive constraints, normalized utility, Myerson's payment identity, threshold payment for deterministic allocations, single crossing, adverse selection and information rents.

**Resources:** R, CS364A Lecture 3 (*Myerson's Lemma*) and Lecture 4; M, Study Materials §3 and Lecture Notes §3.2; H, foundational single-dimensional sections (locate by contents).

**Theory problem:** For a bidder with value in the unit interval and allocation probability equal to the square of reported value, derive the DSIC payment function under zero utility for the lowest type. Verify it by an explicit deviation calculation.

**Practical exercise:** Plot three allocation functions, identify nonmonotone cases, and numerically integrate the corresponding payment identity. Test truthful utility for randomly sampled types and misreports.

**Deliverable / exit test:** A derivation of the envelope payment formula and explanation of why **monotonicity is necessary**. Guide: **G04**.

### Week 5 — Efficient mechanisms and the Vickrey–Clarke–Groves principle

**Question:** How can we make agents internalize the allocation externality they impose on others?

**Concepts:** Efficient social choice, Groves payments, Clarke pivot rule, Vickrey second-price auction as an instance of VCG, truthful reporting, ex post IR under standard conditions, computational burden, redistribution and budget-balance limitations.

**Resources:** M, Study Materials §2; R, CS364A Lecture 7; EK Ch. 15 (VCG in sponsored search); C, Lecture 3 on mechanism design (selections).

**Theory problem:** For three bidders and two heterogeneous items with unit demand and a specified value matrix, compute (a) welfare-maximizing allocation, (b) optimal welfare with each bidder absent, and (c) each VCG pivot payment.

**Practical exercise:** Code VCG for a tiny assignment problem by brute-force enumeration; check welfare and payments, and write tests for truthful-report dominance at sampled profiles.

**Deliverable / checkpoint 1:** 3–4 page mathematical memo + executable VCG toy model. Grading: assumptions (25%), derivations (35%), tests (25%), limitations (15%). Guide: **G05**.

---

## Module II — Auctions, revenue and computation (Weeks 6–8)

### Week 6 — Auction equilibrium under private values

**Question:** Why do first-price bids shade values whereas second-price bids do not?

**Concepts:** English, Dutch, first-price, second-price; independent private values versus common or interdependent values; symmetric Bayes–Nash bidding, risk neutrality, winner's curse, how reserve prices and entry alter results.

**Resources:** EK Ch. 9; C, Lecture 2 on auctions and bargaining; R, CS364A Lectures 2–3; H introductory auction chapters.

**Theory problem:** Derive the equilibrium first-price bid with an arbitrary number of bidders when values are independent uniform on the unit interval. State the assumptions required; explain why the formula fails if risk aversion or affiliation changes the setting.

**Practical exercise:** Simulate first-price equilibrium and second-price truthful bidding. Report average winner value, expected seller revenue, and individual bidder utility by quantiles of value.

**Deliverable:** Three graphs and a two-page memo on the tradeoff between bid shading, winning probability, and expected payoff. Guide: **G06**.

### Week 7 — Revenue equivalence, optimal auctions, and reserves

**Question:** What determines optimal selling rules when the seller cares about revenue rather than pure efficiency?

**Concepts:** Revenue equivalence assumptions; expected payment identity; virtual valuations; regular distributions; Myerson's optimal auction; reserve prices; allocative distortion; thin markets and asymmetric bidders as limitations.

**Resources:** M, Study Materials §3.4; R, CS364A Lectures 5–6; H chapters on revenue optimization; C, Lecture 3 on mechanism design.

**Theory problem:** For independent uniform values, derive the virtual-value function and the optimal monopoly reserve for one seller with zero value for retaining the object. Compare welfare and revenue with the efficient no-reserve auction.

**Practical exercise:** Simulate second-price auctions with varying reserves and bidder counts; show uncertainty intervals, and check that the revenue-maximizing reserve is near the theoretical benchmark under the model's assumptions.

**Deliverable:** A simulation report with theory-versus-data comparison. Guide: **G07**.

### Week 8 — Multi-item auctions, combinatorial allocation and implementation

**Question:** What goes wrong with item-by-item auctions when bidders care about packages rather than individual items?

**Concepts:** Additive, unit-demand and complementary valuations; combinatorial auction winner determination; exposure problems; generalized second-price (GSP) versus VCG sponsored-search payments; simple versus optimal mechanisms; approximate optimization, communication and bidder cognition.

**Resources:** R, CS364A Lecture 8 and selected CS364B lectures; EK Ch. 15; C, lectures on auctioning many similar items or spectrum; CT lecture materials on auctions and mechanisms.

**Theory problem:** Construct a two-item example with complementarity in which selling items separately is inefficient at some price/bid profile. Solve welfare-maximizing package allocation, then discuss how truthful pricing may depend on the entire vector of bids.

**Practical exercise:** Enumerate package assignments for up to four items under XOR bids. Increase the number of items and record growth in feasible bundles and runtime; keep claims about general complexity distinct from empirical timing.

**Deliverable / checkpoint 2:** 4–5 page auction-design note comparing VCG, item auctions and practical simplified formats, including computational and human constraints. Guide: **G08**.

---

## Module III — Matching, assignment and institutional rules (Weeks 9–12)

### Week 9 — Two-sided stable matching

**Question:** How can a market allocate partners without transfers when participants have ordinal preferences?

**Concepts:** One-to-one matching, individual rationality, blocking pairs, stability, deferred acceptance (DA), proposer-optimal stable outcome, strategic manipulation by the non-proposing side, termination and computational efficiency.

**Resources:** S, *Mini Course on Matching*, overview; R, CS364A Lecture 10; P, two-sided matching reading list; C, Introduction to Auctions and Market Design (matching selections).

**Theory problem:** Run proposer-side DA step by step for a market with at least three agents on each side. Identify blocking pairs for a different proposed assignment, and give an argument for the stability of DA.

**Practical exercise:** Implement DA with ranked preferences, acceptor priorities, and capacities equal to one. Add a stability checker, randomized tests, and demonstrate that reversing the proposing side can change the stable result.

**Deliverable:** Pseudocode, working implementation, and a proof sketch of stability. Guide: **G09**.

### Week 10 — School choice: priorities, incentives and fairness

**Question:** Why does the assignment rule matter when students compete for priority-constrained school seats?

**Concepts:** Student-proposing DA with school priorities and capacities; Boston/immediate acceptance; justified envy; priorities versus preferences; strategy-proofness for students under standard DA assumptions; why Boston can encourage strategic ranking; efficiency–stability tradeoffs. Distinguish **house-allocation TTC** from **school-choice adaptations of TTC**.

**Resources:** S, *Matching* Lecture 3 (*School Choice*); P, student assignment and school-choice topics; CT, matching homework; EK Ch. 10 for the allocation lens.

**Theory problem:** Construct a small school-choice instance in which an applicant can improve the outcome from Boston by misreporting preferences; verify that student-proposing DA does not offer such a gain for that instance with fixed priorities.

**Practical exercise:** Implement Boston and student-proposing DA for multiple capacities; compare truthfulness pressure, preference ranks, priority violations and unmatched students under fixed priority structures.

**Deliverable:** An institutional memo on the legitimate tradeoffs among stability, rank welfare, incentives, neighborhood priorities, and participation. Guide: **G10**.

### Week 11 — One-sided assignment and top trading cycles

**Question:** What changes when agents own or are endowed with claims to indivisible objects?

**Concepts:** House allocation, property rights, individual rationality relative to endowments, core, top trading cycles (TTC), Pareto efficiency, exchange cycles and absence of monetary transfers; difference between TTC for ownership and school-choice TTC variants.

**Resources:** S, *Matching* Lecture 1 (*House Allocation and Housing Markets*); P, one-sided matching; EK Ch. 10 (matching and prices) as contrast.

**Theory problem:** Solve TTC by hand in a four-agent housing market; verify that every agent gets an object weakly preferred to the endowment and discuss why the outcome is in the core under standard strict-preference assumptions.

**Practical exercise:** Implement TTC with endowments and strict rankings; write randomized tests for feasible assignments and endowment individual rationality.

**Deliverable:** A diagram of trading cycles plus two pages contrasting stable two-sided matching and core one-sided exchange. Guide: **G11**.

### Week 12 — Kidney exchange, constraints and matching with contracts

**Question:** How do real constraints transform a clean matching model into an operational system?

**Concepts:** Compatibility graphs; cycles and chains; two-way/three-way exchanges; altruistic donors; integer programming and NP-hard variants of constrained cycle packing; matching with contracts and substitutability; distributional and clinical constraints; robustness to failed matches.

**Resources:** S, *Matching* Lecture 2 (*Kidney Exchange*) and relevant branching/contract slides; R, CS364A Lecture 10; I's account of applied market design; P, matching research reading list.

**Theory problem:** Given a directed compatibility graph, enumerate feasible cycles of length two or three and select a vertex-disjoint set maximizing weighted transplants. Contrast this with ordinary one-to-one stable matching.

**Practical exercise:** Enumerate all feasible short cycles for a toy graph and solve a maximum-weight packing by brute force or integer programming. Introduce a failure probability and compare expected versus nominal transplants.

**Deliverable / checkpoint 3:** A 4–5 page kidney-exchange or school-choice design note, with constraints, objective, feasibility tests and equity discussion. Guide: **G12**.

---

## Module IV — Platform markets, robustness, welfare, and a capstone (Weeks 13–16)

### Week 13 — Platform markets, dynamics, thickness and congestion

**Question:** Why can a technically efficient matching rule fail in a thin, decentralized or time-sensitive market?

**Concepts:** Two-sided participation, liquidity/thickness, congestion, speed, safety/trust, waiting costs, timing and batch matching, network effects and externalities, strategic platform pricing, recommendation/ranking effects, dynamic reoptimization.

**Resources:** I (market-design process and market failures); EK Ch. 17 (*Network Effects*) and Ch. 15 (*Sponsored Search*); CT current-course topics on networks and recommendation; C applications and economic-engineering lectures.

**Theory problem:** Write a simple welfare or platform objective with a per-period waiting cost and a match-quality payoff. Explain how greater batching can increase quality but also waiting costs; do not claim a universal optimal batch length.

**Practical exercise:** Simulate agents arriving over time with preferences; compare immediate greedy matching to matching every fixed number of periods. Track matched share, quality, waiting time and unmatched inventory.

**Deliverable:** A platform-design experiment with sensitivity analysis and a short statement of what is and is not identified by the simulation. Guide: **G13**.

### Week 14 — Welfare, fairness, strategy, and empirical evaluation

**Question:** How can an economist evaluate mechanisms without conflating model predictions with causal evidence?

**Concepts:** Utilitarian versus distributional welfare; rank-based metrics; justified envy and stability; constraints and group objectives; ex ante versus ex post comparisons; experimental and quasi-experimental evaluation; selection, interference, strategic response, policy counterfactuals, sensitivity and robustness.

**Resources:** S, *Minimalist Market Design* (social justice, affirmative action, institutional reform slides); CT lectures on social choice and civic systems; I; P's market-design readings.

**Theory problem:** Define at least three non-equivalent performance measures for the same allocation system. Construct an example where changing the rule improves one measure and worsens another.

**Practical exercise:** Build a simulation design sheet specifying data-generating process, treatment rules, outcomes, confidence intervals, subgroup checks and strategic-behavior scenarios. If using real data, address identification, privacy and selection.

**Deliverable:** Pre-analysis plan for the capstone, including baseline, estimands, metrics, and falsification/sensitivity checks. Guide: **G14**.

### Week 15 — Impossibility results and robust implementation

**Question:** Which combinations of desirable properties are impossible without stronger assumptions or tradeoffs?

**Concepts:** Arrow's social-choice impossibility (subject to its domain and axioms), Gibbard–Satterthwaite for deterministic unrestricted voting with at least three alternatives, Myerson–Satterthwaite bilateral-trade impossibility under standard information assumptions; approximation, bounded rationality, institutional simplicity and credibility.

**Resources:** EK Ch. 23 (*Voting*); SL social choice and mechanism design sections; M notes on screening/IR; R relevant lecture notes; C on practical design and implementation constraints.

**Theory problem:** For bilateral trade with privately known buyer value and seller cost, explain why efficiency, appropriate incentive conditions, IR and budget balance conflict under the classical theorem's assumptions. Then specify which condition a real policy might relax and why.

**Practical exercise:** Create an evaluation grid for three candidate mechanisms with rows for efficiency, incentives, IR, budget balance, fairness, computational requirements, information burden and robustness. Identify what is verified, what is conjectural, and what would require empirical evidence.

**Deliverable / checkpoint 4:** 2–3 page feasibility-and-tradeoffs memo. Guide: **G15**.

### Week 16 — Capstone: design, implement, stress-test, explain

**Question:** Can you defend a market-design choice to economists, operators, affected participants, and policymakers?

**Default capstone:** **School choice mechanisms under heterogeneous priorities and capacities.** Compare student-proposing DA, Boston/immediate acceptance, and—if feasible—a carefully documented TTC school-choice variant. **Do not simply transplant house-exchange TTC with endowments into a school setting without specifying how priorities/ownership are represented.** If implementation time is scarce, compare DA versus Boston only and do it carefully.

**Alternative topics:** (a) VCG versus simple allocation for sponsored search, (b) reserve-price policies in repeated auctions, (c) short-cycle kidney exchange with failure risk, or (d) dynamic batching in a two-sided platform. Pick one topic, not all.

**Resources:** Revisit the two strongest primary resources for your chosen problem, one methodological reference (R/M/S), and one application paper (I or P). Use G16's capstone template.

**Tasks:** Finalize the setting and welfare criterion; encode the competing mechanisms and constraints; validate results with small hand-checkable instances; run prespecified simulations; analyze tradeoffs and model dependence; and discuss how field data or a pilot could confirm or contradict the simulation.

**Final deliverables:**

1. **Research brief (8–12 pages)** with executive summary, institutional problem, explicit assumptions, formal model, mechanism descriptions, predictions, design, results, limitations, and recommendation.
2. **Reproducible repository / folder:** scripts, test cases, fixed seeds, generated tables/plots, and a README.
3. **One-page decision memo:** recommended rule, who gains and loses, practical constraints, and what evidence you need next.
4. **Five-minute presentation:** problem → mechanism → result → unresolved tradeoff.

**Exit test:** You can distinguish a mathematical guarantee from a simulation result, explain whether a proposal is incentive-compatible or merely approximately robust, and state which empirical assumptions are needed for policy claims. Guide: **G16**.

---

## Progressive capstone checkpoints and standards

| Due | Component | Standard for a strong submission |
|---|---|---|
| End week 1 | Design canvas | Specifies participants, types, feasible outcomes, information and objective without ambiguity. |
| End week 5 | Formal mechanism exercise | Correct DSIC/BIC/IR definitions and VCG calculations, with hand checks and counterexamples. |
| End week 8 | Auction design note | States risk neutrality, distribution, reserve and information assumptions; compares welfare, revenue and feasibility. |
| End week 12 | Matching implementation | Uses explicit priorities/endowments, passes stability or feasibility tests, and has diagnostic instances. |
| End week 14 | Pre-analysis plan | Prespecifies metrics, simulation assumptions, robust comparisons and subgroup interpretations. |
| End week 16 | Final package | Is reproducible, makes bounded claims, discusses fairness/implementation, and suggests a credible evaluation strategy. |

### Assessment rubric (self-grading, 100 points)

- **Formal modeling — 20:** players, feasible set, type support, information, utility/payments, institutional objective.
- **Proofs and incentives — 20:** correct equilibrium concept, precise claims, proofs or valid counterexamples.
- **Computation — 20:** valid algorithms, unit tests, complexity awareness, reproducibility.
- **Evaluation — 20:** relevant welfare/IR/stability/fairness measures, uncertainty, sensitivity, identification limits.
- **Interpretation — 20:** institutional realism, clarity, tradeoffs, implementability and explicit limitations.

**Mastery thresholds:** 85–100 = ready to read current research independently in the chosen subfield; 70–84 = solid grasp, revisit weakest proof/implementation areas; below 70 = return to weeks 3–5 or 9–12 and reconstruct examples by hand before advancing.

## Suggested weekly study log

Copy the following block for each week:

```markdown
### Week [number] — [title]
- Hours: lecture __ / reading __ / proofs __ / coding __
- Assumptions I can state from memory:
- Main derivation / proof reconstructed without notes:
- One counterexample or failure mode:
- Code/tests completed and reproducible location:
- Remaining confusion and one research question:
- Deliverable completed? [ ]
```

## How to approach proofs and experiments

- Start with a two-agent or two-type case. Write all messages and feasible allocations explicitly.
- Always name the equilibrium or truthfulness notion before declaring a mechanism incentive-compatible.
- Check transfers' direction and whether the designer's budget matters. Do not confuse **zero net payments** with **nonnegative designer revenue**.
- Distinguish **Pareto efficiency**, **welfare maximization**, **stability**, and **respect for priorities**. They are not synonyms.
- Treat empirical plots as consequences of a **specified data-generating process**, not as general theorem proofs.
- For matching, save both the preference lists **and** capacity/priority rules so results can be replicated.
- Avoid claims that any mechanism is always fair, optimal, or manipulation-free: specify the domain and assumptions.

## Start here: the first seven days

**Day 1:** Read G01 and the beginning of I; make your design canvas.  
**Day 2:** Review EK Ch. 6 strategically; watch part of C's market-design introduction.  
**Day 3:** Read R's Lecture 1 and create a page of definitions.  
**Day 4:** Work the three-market modeling exercise (ad auction, school choice, kidney exchange).  
**Day 5:** Write a tiny allocation rule in Python/R and test a hand-built case.  
**Day 6:** Rewrite your canvas to include a plausible participant deviation and an equity criterion.  
**Day 7:** Submit your one-to-two-page canvas to yourself, check it against the rubric, and create a folder for the remaining 15 weeks.

---

## Reading integrity and credits

This curriculum is original instructional synthesis drawing on the publicly accessible course and book pages linked above; it does **not** reproduce their lecture notes or full textbook chapters. Read author/publisher conditions before printing, distributing or uploading books and manuscripts. If a video or assignment link moves, enter through the corresponding course landing page. The Coursera option is not required and may not be free under current enrollment terms.

**Companion crosswalk:** G01–G05 = foundations; G06–G08 = auctions; G09–G12 = matching; G13–G16 = platforms, evaluation, impossibility and capstone. The companion contains equations, worked examples, misconceptions and practice checks keyed to these weeks.
