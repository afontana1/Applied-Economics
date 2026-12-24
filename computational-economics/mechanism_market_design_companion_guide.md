# Mechanism Design and Market Design: Companion Learning Guide

*A graduate-level, self-contained conceptual and mathematical guide for the accompanying 16-week curriculum.*

**How to use:** Read section G01 alongside week 1, G02 alongside week 2, and so on. Derive each key equation without looking at the solution, then attempt the section's self-checks. Return to the linked primary sources for full proofs, edge cases, and contemporary research.  

## Road map: what makes the field coherent?

A mechanism is a system of rules that maps participant actions or messages to outcomes. It can set prices, select winners, assign seats, approve trades, or ask people to report preferences. Because the participants have their own objectives and private information, you do not control outcomes just by setting rules: you must predict what people will actually do under those rules. **Mechanism design** asks which rules achieve a specified objective given strategic behavior. **Market design** uses this reasoning, plus data, computation, institutional knowledge, and experimentation, to build workable markets.

Three examples will recur throughout the guide:

1. **Selling a license:** bidders privately know how much the license is worth. The designer may want high social surplus, high public revenue, or competition; these can conflict.
2. **Assigning schools:** students have private preferences while schools have priorities and capacities. A stable assignment may not maximize the average reported preference rank, and truthful reporting depends on the algorithm.
3. **Exchanging kidneys:** compatibility and logistical constraints replace ordinary monetary bidding. The principal challenge is finding medically feasible exchange cycles or chains that participants will accept and that can be executed reliably.

The formal cycle of a market-design study is: **specify feasible outcomes → model types and incentives → select a rule → characterize equilibrium → prove desirable properties → implement an algorithm → test robustness → measure welfare/equity → revise the design**. It is usually a cycle rather than a linear one.

## Notation used throughout

| Symbol | Meaning |
|---|---|
| Agents indexed by i | A finite collection of participants |
| Type of agent i, written theta_i | Privately observed value, cost, preference, or information |
| Type profile theta | Collection of agents' types |
| x | Allocation; may be a scalar probability, vector, matching, or combinatorial assignment |
| p_i | Payment **from** agent i to the mechanism; negative means an agent receives a transfer |
| v_i(x, theta_i) | Valuation of allocation x given type theta_i |
| u_i | Quasi-linear utility, when money is permitted |
| q_i | Probability or quantity allocated to agent i in a single-parameter environment |
| F, f | Cumulative distribution and density of values |
| W(x, theta) | Aggregate gross value or welfare from an allocation |

Whenever transfers are available and preferences are quasi-linear, use

$$
u_i(x,p_i;\theta_i)=v_i(x,\theta_i)-p_i.
$$

The letter `u` is conventional; this guide writes it as the italic math symbol within equations. In contexts **without money**, utility is better represented by an ordinal ranking or a context-specific objective, not by inventing monetary transfers. Likewise, sums of reported preference ranks are a possible evaluation index, **not** generally a cardinal social-welfare measure.

---

# G01 — Economic engineering: from a market failure to a design problem (Week 1)

## 1.1 Start with the institution, not the formula

An economist analyzing an existing market asks how outcomes follow from prices, preferences, technology and institutions. A market designer takes some institutional elements as **choice variables**. For example, the designer might choose: who may participate; which messages can be sent; the timing of bids and offers; which allocations are feasible; priority rules; whether money changes hands; the allocation algorithm; reserve prices; and appeal or enforcement rules.

The largest mistake at the outset is to skip constraints. School capacities are physical or legal constraints. Kidney compatibility is clinical. Radio spectrum allocations face interference rules. Truthful revelation of preferences is not ordinarily enforceable by asking people to promise to be truthful. A desirable mathematical outcome can be unattainable if it cannot be implemented in a game participants have reason to play.

Suppose agents have types and an allocation belongs to a feasible set. The first-best allocation for a utilitarian designer with transferable value would solve

$$
x^{\ast}(\theta)\in \arg\max_{x\in\mathcal X}\; W(x,\theta),
\qquad W(x,\theta)=\sum_{i=1}^{n}v_i(x,\theta_i).
$$

This is a **benchmark**, not yet a mechanism. The designer does not automatically know true types. If the reported value changes the allocation or payment, some agents may have incentives to misreport. The mechanism-design problem is to select a message space, rule and payments so that the desired outcome arises under a stated equilibrium concept.

## 1.2 The five parts of a formal design

- **Environment:** who participates, available types, feasibility, preferences and whether transfers exist.
- **Information:** private, public or correlated signals; whether the designer knows type distributions.
- **Behavioral solution:** dominant-strategy equilibrium, Bayes–Nash equilibrium, Nash equilibrium in a complete-information game, or an explicitly behavioral model.
- **Objective:** welfare, expected revenue, total assignments, match quality, stability, equity, administrative simplicity or some combination.
- **Implementation:** calculations, communication, participation, transparency, timing, trust and legal/ethical constraints.

A good design brief states **what is optimized** and **what is required**. For example, one could maximize expected total valuation subject to truthful reporting and the participation constraints, or instead maximize expected revenue subject to truthful reporting and a lower bound on welfare. These problems need not have the same solution.

## 1.3 Efficiency, equity and feasibility can conflict

Consider two students and one seat. Student A values attendance at 10 units, student B at 8, but B has a legally mandated priority. A pure sum-of-values objective picks A; a priority-respecting assignment may pick B. Neither conclusion is meaningful unless the designer states whether these numbers are defensible cardinal utilities, and whether priorities are soft policy goals or binding feasibility rules.

In practice, the *market thickness* (enough potential traders), *congestion* (the ability to process offers or interviews), and *safety* (trust, eligibility, identity, contracts) can be as important as optimality. An elaborate theoretically efficient system may induce low participation or be too opaque for users.

**Self-check:** For a city's affordable-housing lottery, identify agents, private types, eligibility conditions, capacity, objectives, payments, and at least two ways participants might act strategically. **Diagnostic answer:** waiting, eligibility misrepresentation, strategic application order, or listing/ranking manipulation may matter; which ones apply depends on the actual rules.

**Primary study:** [Kominers–Teytelboym–Crawford, *An Invitation to Market Design*](https://www.scottkom.com/assets/articles/Kominers_Teytelboym_Crawford_Invitation_to_Market_Design.pdf); [Cramton lecture archive](https://cramton.umd.edu/auctions-and-market-design/); [Roughgarden CS364A notes](https://theory.stanford.edu/~tim/notes.html).

---

# G02 — Bayesian games, information and interim incentives (Week 2)

## 2.1 A game with types

In a private-information environment, agent i observes their type but not necessarily the types of others. A strategy is a **function from observed type to action**, not just a single action. Beliefs over others' types determine expected payoffs. If types are independent, beliefs about rivals are given by their prior distributions; with correlated types they must be conditioned on the agent's own observation.

Let the action of agent i be a strategy evaluated at their type. A Bayes–Nash equilibrium requires that no agent of any type can increase **conditional expected utility** by changing their action:

$$
\begin{aligned}
&\mathbb E_{\theta_{-i}\mid\theta_i}
\big[u_i(s_i(\theta_i),s_{-i}(\theta_{-i});\theta_i)\big]\\
&\quad\geq
\mathbb E_{\theta_{-i}\mid\theta_i}
\big[u_i(a_i,s_{-i}(\theta_{-i});\theta_i)\big]
\qquad\text{for every feasible deviation }a_i.
\end{aligned}
$$

This differs from dominant-strategy optimality, where the inequality must hold at **every action profile of the other players**, without relying on a belief distribution.

The distinction between **ex ante**, **interim**, and **ex post** is fundamental:

- **Ex ante:** before learning one's type; integrate over all types.
- **Interim:** after learning one's own type but before other types are revealed; integrate over opponents' types conditional on one's information.
- **Ex post:** after a full type profile is realized; evaluate the realized outcome.

An allocation can be attractive on average but give a particular type negative interim utility, leading that type to avoid the market.

## 2.2 Worked example: first-price auction with two uniform bidders

There is one item, two risk-neutral bidders, and each bidder's private value is independently uniformly distributed on the unit interval. Assume no reserve, no ties of positive probability, and symmetric increasing bidding. Suppose the opponent uses a linear rule with half the value as the bid. If you bid an amount below one-half, you win whenever the opponent's type is below twice your bid. Your expected profit from an alternative bid is

$$
\Pi(b\mid v)=(v-b)\Pr(B_{-i}<b)=(v-b)(2b),
\qquad 0\leq b\leq\tfrac12.
$$

The first-order condition is

$$
\frac{\partial\Pi(b\mid v)}{\partial b}=2v-4b=0
\quad\Longrightarrow\quad b^{\ast}(v)=\frac{v}{2}.
$$

The second derivative is negative, and checking boundary bids confirms the candidate. Because every type best responds to an opponent using the same rule, symmetric equilibrium is established. Notice that the first-price rule awards the object to the highest value **in equilibrium**, but bids are not truthful. This is a direct example of why efficient allocation and truthful bidding are different properties.

With two independent uniform draws, the expected maximum valuation is two-thirds and the expected minimum is one-third. The winning first-price bid equals half the maximum value. Consequently,

$$
\mathbb E[\text{first-price revenue}]
=\frac12\mathbb E[\max(V_1,V_2)]
=\frac13.
$$

In a second-price auction with truthful bidding, the seller receives the second-highest value, also expected to be one-third. This equality will later become a special case of revenue equivalence; it is **not** a general equality across all environments.

## 2.3 How to reason about distributional assumptions

Changing the value distribution changes winning probabilities and generally the best-response bidding function. Correlated signals affect conditional beliefs. Risk aversion often changes bidding in first-price auctions because it changes the tradeoff between surplus conditional on winning and the probability of winning. Common values introduce the winner's curse: winning can be bad news about the underlying value because your signal may have been unusually optimistic relative to competing signals.

**Self-check:** Why is the relevant probability in the worked example the probability that the rival bids less than your bid, rather than the probability that the rival's value is less than yours? **Answer:** allocation depends on submitted bids; the rival's bidding function maps values into bids. A value comparison is equivalent only when the common strategy is increasing and bids are compared accordingly.

**Primary study:** [Roughgarden Lecture 2](https://theory.stanford.edu/~tim/notes.html); [MIT 14.124 lecture notes](https://ocw.mit.edu/courses/14-124-microeconomic-theory-iv-spring-2017/pages/lecture-notes/); [Easley–Kleinberg Ch. 9](https://www.cs.cornell.edu/home/kleinber/networks-book/).

---

# G03 — Direct revelation, incentive compatibility and participation (Week 3)

## 3.1 What is a mechanism?

A mechanism specifies a message space for each participant and an outcome function. A **direct mechanism** asks participants to announce their types and applies an allocation and payment rule to the reports:

$$
(\hat\theta_1,\ldots,\hat\theta_n)
\longmapsto
\left(x(\hat\theta),p_1(\hat\theta),\ldots,p_n(\hat\theta)\right).
$$

If the agent's true type differs from the report, the utility calculation must continue to use the **true valuation**, not the reported one. This is the source of most novice IC errors.

### Dominant-strategy incentive compatibility (DSIC)

Truthful reporting is a weakly best response for every agent, for all realizations/reports of the others:

$$
\begin{aligned}
&v_i(x(\theta_i,\hat\theta_{-i}),\theta_i)
-p_i(\theta_i,\hat\theta_{-i})\\
&\quad\geq
v_i(x(\hat\theta_i,\hat\theta_{-i}),\theta_i)
-p_i(\hat\theta_i,\hat\theta_{-i})
\end{aligned}
$$

for all agents, true types, own misreports and others' reports.

### Bayesian incentive compatibility (BIC)

Truth is a best response **in expectation over rivals' types**, when rivals truthfully report:

$$
\begin{aligned}
&\mathbb E_{\theta_{-i}\mid\theta_i}
[u_i(x(\theta_i,\theta_{-i}),p_i(\theta_i,\theta_{-i});\theta_i)]\\
&\quad\geq
\mathbb E_{\theta_{-i}\mid\theta_i}
[u_i(x(\hat\theta_i,\theta_{-i}),p_i(\hat\theta_i,\theta_{-i});\theta_i)].
\end{aligned}
$$

DSIC implies BIC when the same Bayesian environment is specified, but BIC does not generally imply DSIC. BIC depends on beliefs and on opponents following the equilibrium strategy; DSIC is a stronger pointwise property.

## 3.2 Individual rationality (IR) is a separate restriction

Even a truthful mechanism can force a participant into negative utility. A mechanism respects **ex post IR** if every truthful participant obtains at least the opt-out payoff at every realized type profile. **Interim IR** asks for nonnegative expected utility conditional on own type; **ex ante IR** requires it only before types are realized. Their strength and timing differ. In school choice, participation benefits may be expressed through an outside-option ranking instead of transfers.

The designer should also separately define **budget balance**. With positive payments into the mechanism, ex post no-deficit requires

$$
\sum_i p_i(\hat\theta)\geq 0
\qquad\text{for every report profile}.
$$

Exact budget balance instead requires equality to zero. The two are not equivalent. Auctions commonly raise revenue and therefore fail **exact** budget balance while satisfying no-deficit.

## 3.3 Worked two-type screening example

A buyer is either low-value (value 1) or high-value (value 3), and the object can be allocated or not. Consider the direct rule:

| Report | Allocation | Payment |
|---|---:|---:|
| Low | 0 | 0 |
| High | 1 | 2 |

The low type gets zero by reporting Low and would receive utility of negative one by reporting High. The high type gets utility one by reporting High and zero by reporting Low. Therefore truth-telling is weakly optimal for both. Both truthful utilities are nonnegative, so the mechanism is individually rational at both types, relative to an outside option of zero.

This is an important contrast: **revenue or efficiency alone does not establish IC**. We verified each deviation and each type. A high-type payment of 4 would make their truthful utility negative, and they would prefer opting out (or misreporting Low). The allocation rule could remain the same while IC or IR fails.

## 3.4 The revelation principle, carefully stated

Suppose an indirect game has a Bayes–Nash equilibrium with an outcome function generated by equilibrium messages. Build a direct mechanism that asks each person for their type, computes the message that the **selected equilibrium strategy** would have sent for that report, and applies the original outcome rule. Reporting one's true type reproduces the original equilibrium outcome distribution. If misreporting were profitable in the direct mechanism, a corresponding deviation would have been profitable in the original equilibrium, a contradiction.

This principle says that, **for the outcomes of the chosen equilibrium and under the model's assumptions**, one can study truthful direct mechanisms without loss of generality. It does not say all possible equilibria become truthful, that direct mechanisms are easy to run, that agents literally know their types perfectly, or that constraints such as privacy/communication disappear.

**Self-check:** If a mechanism is BIC but an ex post type profile gives one agent negative utility, what has failed? **Answer:** Ex post IR may fail; BIC alone says nothing about participation. Whether interim IR holds needs a separate conditional expectation calculation.

**Primary study:** [MIT Study Materials §§1–3](https://ocw.mit.edu/courses/14-124-microeconomic-theory-iv-spring-2017/pages/study-materials/); [Roughgarden Lecture 2](https://theory.stanford.edu/~tim/notes.html).

---

# G04 — One-dimensional incentive compatibility and payment identities (Week 4)

## 4.1 An unusually powerful simplification

In a **single-parameter** environment, an agent's private information is a scalar value. Normalize allocations so that a probability or quantity is represented by a function between zero and one; expected utility from report r is

$$
U(v,r)=v\,q(r)-p(r).
$$

Under DSIC, truth must maximize this expression for every value. For types with values in an interval, truthfulness imposes a simple relationship between the allocation function and payment. A monotone nondecreasing allocation rule can be implemented truthfully with suitable payments, while a nonmonotone allocation rule cannot be truthful in this standard scalar quasilinear model.

Why? Take two values where the high value exceeds the low value, and consider the IC inequalities. Adding them eliminates payments and yields

$$
(v_H-v_L)\,[q(v_H)-q(v_L)]\geq0.
$$

Thus the higher type must receive at least as much expected allocation as the lower type. This is not a claim that every nonmonotone real-world rule is inherently unethical: it is an incentive characterization within a specified utility and information model.

## 4.2 Envelope theorem and the payment identity

Let truthful expected utility be the value function

$$
U(v)=v q(v)-p(v).
$$

The envelope theorem gives, at points of differentiability,

$$
U'(v)=q(v).
$$

Integrating from the lowest value, normalized here to zero, gives

$$
U(v)=U(0)+\int_0^v q(t)\,dt.
$$

Rearranging provides the **payment identity**:

$$
\boxed{\displaystyle
p(v)=v q(v)-\int_0^v q(t)\,dt-U(0).
}
$$

The payment is pinned down up to the constant utility granted to the lowest type, subject to participation and other requirements. For a deterministic take-it-or-leave-it threshold, the winning type pays the threshold; that is the familiar critical-value principle.

## 4.3 Worked example: increasing allocation probability

Let the probability of allocation equal the square of the reported scalar value on the unit interval:

$$
q(v)=v^2,
\qquad U(0)=0.
$$

The payment identity gives

$$
p(v)=v^3-\int_0^v t^2\,dt
=v^3-\frac{v^3}{3}
=\frac{2v^3}{3}.
$$

To verify truthfulness directly, hold the agent's true value at v and let the reported type be r. Then

$$
U(v,r)=v r^2-\frac{2r^3}{3},
\qquad
\frac{\partial U(v,r)}{\partial r}=2r(v-r).
$$

For nonnegative r, utility rises until r reaches v and falls afterward. Thus truth is optimal, including at interval boundaries. The truthful utility is

$$
U(v,v)=\frac{v^3}{3}\geq0.
$$

The function is DSIC and ex post IR for this one-agent environment, with the stated normalization.

## 4.4 Screening with two types: which constraint binds?

Consider values with high and low types and two offered quality-payment bundles. A pair of IC constraints is

$$
\begin{aligned}
v_Lq_L-p_L&\geq v_Lq_H-p_H,\\
v_Hq_H-p_H&\geq v_Hq_L-p_L.
\end{aligned}
$$

Write differences in quality and payment as the high bundle minus the low bundle. Rearranging gives

$$
v_L(q_H-q_L)\leq p_H-p_L\leq v_H(q_H-q_L).
$$

The difference in payments must be large enough to deter the low type from mimicking high, but not so large that high types mimic low. The interval is nonempty when quality is weakly increasing with type. In familiar adverse-selection models, the low type's participation constraint and the high type's downward IC constraint often bind **under standard optimal-contract assumptions**; this is not a universal shortcut without checking the objective and domain.

## 4.5 Where the lemma stops

The elegant characterization assumes one-dimensional types, quasilinear preferences and a particular outcome space. Multi-dimensional valuations, correlated information, budget constraints, or externalities require more complex incentive conditions. Allocation monotonicity by itself is also not a replacement for writing the correct payments and checking IR.

**Self-check:** If a value-5 agent wins only when reporting at least 4, what payment can a deterministic single-item DSIC mechanism charge a winning agent under the usual normalization? **Answer:** the threshold payment, 4, not the bid of 5; otherwise the winner might gain by shading the report while keeping the allocation.

**Primary study:** [Roughgarden Lecture 3, *Myerson's Lemma*](https://theory.stanford.edu/~tim/notes.html); [MIT screening/optimal mechanisms](https://ocw.mit.edu/courses/14-124-microeconomic-theory-iv-spring-2017/pages/study-materials/); [Hartline manuscript](https://jasonhartline.com/MDnA/).

---

# G05 — Efficient revelation: the Vickrey–Clarke–Groves mechanism (Week 5)

## 5.1 Social surplus and externality payments

Suppose valuations are quasilinear and the designer can choose an allocation maximizing the sum of reported valuations. Groves mechanisms choose a welfare-maximizing allocation and set each payment so that an agent's own payoff, plus a term unrelated to that agent's report, moves with total reported welfare.

Let the allocation chosen by the mechanism be

$$
x^{\ast}(\hat\theta)\in\arg\max_{x\in\mathcal X}
\sum_j v_j(x,\hat\theta_j).
$$

The common **Clarke pivot payment** for agent i is

$$
\boxed{\displaystyle
p_i(\hat\theta)=
\max_{x\in\mathcal X_{-i}}\sum_{j\ne i}v_j(x,\hat\theta_j)
-\sum_{j\ne i}v_j(x^{\ast}(\hat\theta),\hat\theta_j).
}
$$

The first term is other agents' maximum welfare when i is absent, and the second is others' welfare when i participates. The difference is the externality imposed by i's presence. The feasible set without i must be defined appropriately for the application.

Holding others' reports fixed, agent i's utility when their true type is used can be rearranged as

$$
\begin{aligned}
u_i&=v_i(x^{\ast},\theta_i)-p_i\\
&=\Big[v_i(x^{\ast},\theta_i)+\sum_{j\ne i}v_j(x^{\ast},\hat\theta_j)\Big]
-\underbrace{\max_{x\in\mathcal X_{-i}}\sum_{j\ne i}v_j(x,\hat\theta_j)}_{\text{independent of i's report}}.
\end{aligned}
$$

Truthful reporting leads the allocation rule to maximize the bracketed expression over all feasible allocations, so no alternative report can improve it. This is the core DSIC logic; it is stronger than an equilibrium statement that assumes rivals' types follow a particular distribution.

## 5.2 Worked assignment example

Three bidders want at most one of two different items. Values are additive across the table only for the purpose of evaluating single-item assignments; each bidder can receive **at most one** item.

| Bidder | Item X | Item Y |
|---|---:|---:|
| A | 10 | 4 |
| B | 8 | 7 |
| C | 4 | 9 |

The efficient assignment gives X to A and Y to C, with total reported value 19. Calculate payments by removing each winner:

- **Without A**, the best allocation gives X to B (8) and Y to C (9), yielding 17. **With A**, other agents get 9 (only C wins). A's pivot payment is 8.
- **Without C**, the best allocation gives X to A (10) and Y to B (7), yielding 17. **With C**, other agents get 10. C's pivot payment is 7.
- **Without B**, the best allocation remains X to A and Y to C, yielding 19. **With B**, other agents' welfare is 19. B's pivot payment is 0.

Therefore the realized net utilities are 2 for A, 0 for B and 2 for C, and the mechanism collects 15. These payments are **not** generally each winner's own reported value, nor simply the second-largest value in their item's column: package and assignment externalities matter.

## 5.3 What VCG does and does not guarantee

With the usual quasilinear assumptions and exact welfare optimization, a Groves mechanism is DSIC. The Clarke pivot form is generally ex post IR and no-deficit in standard private-value allocation environments with voluntary participation, nonnegative values and a feasible exclusion option. **Those conclusions need not survive arbitrary cost structures, public-project settings or externalities.** VCG does not generically yield exact budget balance; efficient truthful mechanisms can require subsidies in some environments. VCG can also be sensitive to coalition behavior, identities, or the computational burden of solving an optimization problem repeatedly.

Most importantly, a VCG mechanism that uses an **approximate** allocation optimizer is not automatically DSIC merely because you apply the same externality formula. The proof relies on maximizing the reported welfare objective over the promised feasible set. Truthful approximation requires special design.

**Self-check:** Why does a losing bidder sometimes pay zero? **Answer:** In the standard pivot mechanism, if the bidder's presence does not change anyone else's welfare-maximizing feasible allocation, they impose no externality. This need not characterize every Groves payment normalization.

**Primary study:** [MIT study materials §2](https://ocw.mit.edu/courses/14-124-microeconomic-theory-iv-spring-2017/pages/study-materials/); [Roughgarden Lecture 7](https://theory.stanford.edu/~tim/notes.html); [Easley–Kleinberg Ch. 15](https://www.cs.cornell.edu/home/kleinber/networks-book/).

---
# G06 — First-price, second-price, common-value and interdependent-value auctions (Week 6)

## 6.1 Auction formats are games, not just pricing formulas

In a **sealed-bid first-price auction**, the highest bidder wins and pays their own bid. In a **sealed-bid second-price auction** with one item and standard private values, the highest bidder wins and pays the largest losing bid. An **English auction** allows competing ascending offers; a **Dutch auction** is descending and typically stops when someone accepts. There are useful strategic correspondences between English/second-price and Dutch/first-price formats under appropriate assumptions, but informational and dynamic differences can make them behave differently in practice.

In the private-value second-price auction, truthful bidding is weakly dominant. To see why, fix the largest rival bid, call it the threshold. If your value exceeds the threshold, winning at that threshold gives nonnegative surplus; a lower bid that causes a loss cannot improve it. If your value is below the threshold, winning would give negative surplus; a truthful lower bid avoids it. Your own bid determines whether you win, but conditional on winning it **does not determine the price**.

A first-price auction lacks that property. Raising your bid improves your probability of winning but makes a win more expensive, so the equilibrium bid is a compromise between markup and market share.

## 6.2 General symmetric first-price bidding

Assume there are n symmetric risk-neutral bidders with values drawn independently from the same atomless distribution, no reserve, and an increasing equilibrium bid function. An agent of type v wins with probability

$$
q(v)=F(v)^{n-1}.
$$

The equilibrium interim utility obeys the envelope formula (under the usual differentiability conditions), with the utility at the lowest zero type normalized to zero:

$$
U(v)=\int_0^v F(t)^{n-1}\,dt.
$$

A winner in the first-price auction pays their bid. Hence the expected payment equals the bid times winning probability:

$$
b(v)F(v)^{n-1}
=vF(v)^{n-1}-\int_0^v F(t)^{n-1}\,dt.
$$

Solving for the symmetric equilibrium bidding rule,

$$
\boxed{\displaystyle
b(v)=v-\frac{\int_0^v F(t)^{n-1}\,dt}{F(v)^{n-1}}.
}
$$

For values uniform on the unit interval, the formula simplifies:

$$
b(v)=v-\frac{v^n/n}{v^{n-1}}
=\frac{n-1}{n}\,v.
$$

The higher the number of bidders, the smaller the proportional shading under this model. This is a **specific equilibrium in a specific environment**, not a universal behavioral law.

## 6.3 Why first-price and second-price revenue can coincide

For n uniform bidders, the expected winning first-price bid is the fraction shown above times the expected maximum value. The expected maximum of n uniform draws is n divided by n plus one. Therefore,

$$
\mathbb E[R_{FP}]
=\frac{n-1}{n}\cdot\frac{n}{n+1}
=\frac{n-1}{n+1}.
$$

The expected second-highest uniform order statistic is also

$$
\mathbb E[R_{SP}]=\frac{n-1}{n+1}.
$$

The **allocation rules** are the same in symmetric increasing equilibrium: the highest-value bidder wins. The equality in expected revenue is a consequence of identical interim allocations and expected utilities for the lowest value types, which are the ingredients of the revenue-equivalence argument developed in G07.

## 6.4 The winner's curse is not ordinary bid shading

Private-value models assume your value is fixed for you and is not determined by others' signals. In a **common-value** auction, the object has an underlying value that no one knows perfectly; bidders receive private signals about it. Winning often means your signal is the highest, so your estimate may be optimistically selected. The conditional expectation of the common value after winning can be lower than its expectation based only on your signal:

$$
\mathbb E[V\mid s_i,\text{win}]
\quad\text{can be below}\quad
\mathbb E[V\mid s_i].
$$

A rational bidder adjusts to the informational content of winning. Bid shading in a first-price private-value auction, by contrast, arises **even when a bidder knows their own value exactly**, because payment equals the chosen bid. Confusing these two mechanisms leads to poor auction-design advice.

**Common pitfalls:** assuming revenue equivalence with entry fees or unequal types without checking hypotheses; applying the uniform bid formula to risk-averse or correlated bidders; treating a bidder's own private estimate as an unbiased common value conditional on winning.

**Self-check:** For five independent uniform bidders, what is the equilibrium first-price bid of someone valuing the item at 0.75? **Answer:** four-fifths of 0.75, or 0.60, under the standard no-reserve symmetric risk-neutral model.

**Primary study:** [Cramton lectures, auctions and bargaining](https://cramton.umd.edu/auctions-and-market-design/); [Easley–Kleinberg Ch. 9](https://www.cs.cornell.edu/home/kleinber/networks-book/); [Roughgarden notes](https://theory.stanford.edu/~tim/notes.html).

---

# G07 — Expected revenue, virtual values and optimal reserve prices (Week 7)

## 7.1 Revenue equivalence is a conditional theorem

The **revenue-equivalence principle** says that two mechanisms with the same interim allocation probabilities and the same utility for a benchmark (typically the lowest) type collect the same expected payment from each type, provided the private-value, quasilinear, single-parameter and incentive conditions are appropriate. It does not assert that any two auctions, with any reserve rules and any bidders, always produce the same revenue.

From G04,

$$
\mathbb E[p_i(v)]
=vq_i(v)-\int_0^v q_i(t)\,dt-U_i(0).
$$

If two mechanisms implement the same allocation probability function and have the same normalization, the expected payment identity gives identical payments by type. Taking expectations over types yields the revenue result. Differences can arise when allocation probabilities change, the lowest type's rent changes, bidders have different information or risk attitudes, entry is endogenous, or the environment is not single-parameter.

## 7.2 Deriving virtual values

Let the bidder's value distribution have differentiable cumulative distribution function F and strictly positive density f on its support. An integration-by-parts transformation of the incentive-compatible payment identity yields expected revenue in terms of **virtual surplus**, apart from boundary terms when lowest-type utility is not zero. Define virtual value

$$
\boxed{\displaystyle
\phi(v)=v-\frac{1-F(v)}{f(v)}.
}
$$

Under the standard independent-private-values, regular-distribution model, the seller maximizes expected revenue by assigning the item to an agent with the highest nonnegative virtual value. "Regular" usually means the virtual-value function is nondecreasing. For irregular distributions, ironing is needed; it is incorrect simply to allocate to the bidder with the numerically largest raw virtual value without considering the ironing and monotonicity problem.

The difference between value and virtual value reflects the revenue effects of information rents. Awarding an item to a low-value bidder may increase allocative welfare but can require informational rents that make it undesirable from the revenue-maximizing seller's perspective.

## 7.3 Worked example: uniform values and the reserve rule

For a uniform value on the unit interval,

$$
F(v)=v,\qquad f(v)=1,
\qquad \phi(v)=2v-1.
$$

Virtual value becomes nonnegative at one-half, so the optimal reserve price is one-half in the standard symmetric independent-private-values model for a seller whose own value for retaining the object is zero. For two bidders, a second-price auction with reserve r has expected revenue

$$
R(r)=\frac13+r^2-\frac43r^3,
\qquad 0\leq r\leq1.
$$

This can be computed by separating cases in which one bidder clears the reserve and in which both do, or by integrating expected virtual surplus. Differentiation gives

$$
R'(r)=2r-4r^2=2r(1-2r).
$$

The maximum over the unit interval occurs at

$$
r^{\ast}=\frac12,
\qquad R(r^{\ast})=\frac5{12}.
$$

Without a reserve, revenue is one-third. Under the model, the seller's optimal reserve raises expected revenue from one-third to five-twelfths while sometimes leaving the item unsold, even though a bidder has a positive value. **Revenue maximization sacrifices some allocative efficiency.** If the seller values retaining the item, the benchmark and threshold need to be reformulated.

## 7.4 Why the theory changes institutional design

A regulator auctioning spectrum may care about investment, market structure, competition and public revenue, not seller revenue alone. A platform may care about buyer retention and long-run liquidity, so immediate auction revenue is incomplete as an objective. Changing reserves can change entry and information acquisition, phenomena absent from the simplest model.

A useful empirical procedure is to compare the theory against data: simulate values from an explicitly specified distribution; run the auction under several reserves; repeat for a range of bidder counts; compute sampling variability; and stress test what happens when the assumed distribution is wrong. **Finding the expected theoretical pattern in synthetic data verifies code consistency, not an external causal effect.**

**Self-check:** If a symmetric auction without a reserve always awards the item to the highest value and a reserve sometimes withholds it, are these two mechanisms covered by the *same allocation rule* form of revenue equivalence? **Answer:** No. The probability of winning by type changes under the reserve policy.

**Primary study:** [Roughgarden Lectures 5–6](https://theory.stanford.edu/~tim/notes.html); [MIT study materials, optimal auctions](https://ocw.mit.edu/courses/14-124-microeconomic-theory-iv-spring-2017/pages/study-materials/); [Hartline manuscript](https://jasonhartline.com/MDnA/).

---

# G08 — Multiple items, package values and computational mechanism design (Week 8)

## 8.1 Why multiple items are fundamentally harder

When bidders value combinations, an allocation rule is often a complex optimization problem. **Additive values** mean each additional item contributes its own value; **unit-demand values** mean the bidder values only their favorite single item; **complementary values** mean a bundle is worth more than the sum of separate items in the relevant comparison. Different valuations imply different preferences over packages and different incentives to bid.

Suppose there are two licenses, X and Y. Bidder A values the pair at 15 but either license alone at zero. Bidder B values X at 8 and not Y. Bidder C values Y at 6 and not X. Awarding both to A yields welfare 15; giving X to B and Y to C yields welfare 14, so A should receive the bundle in the efficient allocation. But A might hesitate to bid aggressively in **two separate simultaneous first-price auctions**: winning one license without the other could produce substantial expenditure for zero stand-alone value. This is the **exposure problem**. A package-bid auction can let A express conditional interest in the pair.

## 8.2 Formal winner determination

A simple integer-programming representation uses one binary variable for every bidder-bundle pair. Let each variable indicate whether the bid is selected, and let bundle values be known through submitted bids. Choose bids to maximize total reported value subject to not allocating an item twice and not accepting more than one mutually exclusive bundle per bidder:

$$
\max_{z}\;\sum_i\sum_{S\subseteq G} b_i(S) z_{iS}
$$

subject to

$$
\sum_i\sum_{S\ni g} z_{iS}\leq1
\quad \forall g\in G,
\qquad
\sum_{S\subseteq G}z_{iS}\leq1
\quad \forall i,
\qquad z_{iS}\in\{0,1\}.
$$

There are exponentially many possible bundles as the number of items increases. The general winner-determination problem is computationally difficult (NP-hard for broad classes), but many realistic structured subclasses admit better algorithms. The relevant design challenge is not to declare the problem "impossible to compute": it is to identify exploitable structure, approximate reasonably and maintain appropriate incentives.

## 8.3 Sponsored search: VCG is not GSP

Search advertising is often modeled as allocating ordered slots with different click-through rates. A bidder may have a per-click value, and higher slots yield more expected clicks. Under a separable click-through model, welfare maximization assigns the highest values (appropriately weighted for quality where modeled) to the most valuable slots. VCG payments reflect the displacement externality each advertiser causes to others.

A **generalized second-price (GSP)** rule usually charges a winner based on the bid needed to keep the allocated position under a ranking rule. GSP is **not generally DSIC**, even though its name resembles second-price auctions. Equilibrium behavior and allocation efficiency depend on the implementation and model. Do not infer truthfulness merely from the word "second" in an auction's name.

## 8.4 A mechanism must be computationally credible

The classic VCG argument assumes the mechanism actually selects a welfare-maximizing feasible allocation given reports. If the optimizer occasionally substitutes an approximate or inconsistent allocation, applying a pivot-style formula may not preserve DSIC. Designers may instead use maximal-in-range algorithms, specially constructed truthful approximations, or simpler auctions whose behavior can be analyzed under equilibrium assumptions.

Operational constraints deserve explicit attention: bidding interfaces, substitutes/complements, collusion, false-name bidding, transparency, tie breaking, reserve decisions, computation time and enforceability. A theoretically incentive-compatible format may still be unattractive if the language for submitting valuations is incomprehensibly large.

**Self-check:** Why does a package bid help when items are complements? **Answer:** It permits a bidder to express a valuation that is conditional on obtaining the whole combination, reducing the risk of purchasing an unusable subset through independent bids.

**Primary study:** [Roughgarden CS364A/CS364B notes and videos](https://theory.stanford.edu/~tim/videos.html); [Easley–Kleinberg Ch. 15](https://www.cs.cornell.edu/home/kleinber/networks-book/); [Cornell Tech lecture archive](https://networksmarketscornelltech.github.io/Spring2026/lectures/).

---

# G09 — Two-sided matching: stability and deferred acceptance (Week 9)

## 9.1 Matching replaces monetary prices with preferences and constraints

In the canonical one-to-one marriage or residency-matching model, participants on two sides rank potential partners and possibly staying unmatched. An assignment is **individually rational** if nobody is matched to someone below their outside option. A **blocking pair** consists of a pair who are not matched to each other but each prefers the other to their assigned partner or outside option. A match is **stable** if it is individually rational and has no blocking pair.

Stability can be interpreted as a self-enforcement condition: if a mutually preferred match is feasible outside the assignment system, the mechanism may unravel. Stability is not the same as maximizing a sum of preference ranks and is not synonymous with Pareto efficiency for all participants under arbitrary feasible assignments.

## 9.2 Deferred acceptance in plain language

In applicant-proposing deferred acceptance (DA):

1. Every unmatched applicant applies to their most-preferred option that has not already rejected them.
2. Each acceptor **tentatively holds** the best applicants under its priority or preference order, up to capacity, and rejects the rest.
3. Rejected applicants apply to their next options. Acceptor choices can change when more preferred applications arrive.
4. Stop when no further applications can be made. Tentative holds become final assignments.

The crucial word is **tentative**. Unlike immediate acceptance, a school or acceptor can displace a previously held candidate when a higher-priority one applies later. Under strict preferences and finite sets, the algorithm terminates because every rejected applicant removes at least one pair from further consideration and no pair is applied to twice.

## 9.3 Worked example

Three men propose to three women. The following are strict preferences, from most to least preferred:

| Proposer | Ranking | Acceptor | Ranking |
|---|---|---|---|
| M1 | W1, W2, W3 | W1 | M2, M1, M3 |
| M2 | W1, W2, W3 | W2 | M1, M3, M2 |
| M3 | W2, W3, W1 | W3 | M1, M2, M3 |

**Round 1:** M1 and M2 apply to W1, who holds M2. M3 applies to W2, who holds M3. M1 is rejected.  
**Round 2:** M1 applies to W2. W2 prefers M1 and replaces M3; M3 is rejected.  
**Round 3:** M3 applies to W3. The process ends with M1–W2, M2–W1 and M3–W3.

Could M1 and W1 block? M1 prefers W1, but W1 prefers her match M2. Could M3 and W2 block? M3 prefers W2, but W2 prefers her match M1. No other unmatched pair blocks; the outcome is stable.

## 9.4 A stability proof worth knowing

The standard proof is by contradiction. Suppose a proposer and acceptor both prefer each other to their final matches. The proposer must have applied to this acceptor before applying to the less-preferred final partner (or being unmatched). The acceptor either rejected the proposer then or later displaced them in favor of a more-preferred applicant. Under DA, the acceptor never subsequently holds someone worse than a rejected candidate. Thus the acceptor cannot prefer this proposer to their final match. Contradiction.

With strict preferences and the standard one-to-one framework, **proposer-side DA produces the proposer-optimal stable matching**. Every proposer weakly prefers it to any other stable matching; acceptors get their least-preferred partners among stable matchings. This is a statement about the set of stable outcomes, **not** an unconditional comparison with every conceivable unstable assignment.

## 9.5 Strategic consequences

Under the standard model, truthful preference reporting is a weakly dominant strategy for the **proposing side** of DA. The non-proposing side does not generally have the same guarantee. With couples, complementarities, distributional constraints or evolving priorities, existence of stable matches and strategy-proofness may change or fail.

**Self-check:** Does a stable matching need to minimize the total numerical ranks of assigned partners? **Answer:** No. Stability rules out blocking pairs; rank-sum minimization is a different objective and relies on an arbitrary cardinalization of ordinal preferences.

**Primary study:** [Sönmez mini-course on matching](https://www.tayfunsonmez.net/mini-course/); [Roughgarden Lecture 10](https://theory.stanford.edu/~tim/notes.html); [MIT 14.147](https://ocw.mit.edu/courses/14-147-topics-in-game-theory-fall-2009/).

---

# G10 — School choice, priorities and the Boston versus DA comparison (Week 10)

## 10.1 Schools are not ordinary strategic partners

School-choice models frequently assume students have private preferences but schools have **administratively assigned priorities** (e.g., neighborhood, siblings, lottery numbers), not preferences they strategically misreport. Capacities may exceed one. Students compare schools; school admission choices follow priority lists. This asymmetry is important: a matching mechanism's stability in school choice means it respects priorities in a precise sense, not that schools have personal utility over student identities.

A student has **justified envy** if they prefer some school to their assignment and have higher priority than a student occupying a seat there (assuming eligibility and no special cross-school constraints). A stable school assignment has no justified envy and satisfies feasibility and individual rationality under the modeled priorities and outside options.

## 10.2 Immediate acceptance: the Boston mechanism

The classical Boston mechanism operates by rounds: in round one, schools **permanently** assign seats among applicants ranking them first, using their priorities. Rejected students apply to their second choices in round two; only seats remaining are available. Later rounds fill still-empty seats. A school cannot eject an earlier-round admit for a higher-priority student applying later. Consequently an applicant can suffer by ranking a highly competitive school first and losing access to a safer school that fills immediately.

## 10.3 A concrete manipulation under Boston

There are three students, three schools (A, B, C), and one seat in each. Student preferences are:

| Student | True ranking |
|---|---|
| S1 | A, B, C |
| S2 | A, B, C |
| S3 | B, A, C |

The priority at A is S2 before S1 before S3. The priority at B is S1 before S3 before S2. For C, any strict priority suffices for this example.

**Truthful reports under Boston:** In the first round, A accepts S2 and B accepts S3. S1's first-round A application fails; B is already full in the second round, so S1 eventually receives C.

**Strategic report by S1:** If S1 ranks B first, B considers S1 and S3 together and admits S1 because S1 has higher priority. S1 receives B, which they truly prefer to C. Therefore truthful reporting is **not** a dominant strategy under Boston. This example does not assert that every student can manipulate every instance; it exhibits one profitable deviation, which is sufficient to refute strategy-proofness.

## 10.4 What changes under student-proposing DA

Students first apply to their top choices, but schools hold applicants *tentatively* according to priority. In the same example, A holds S2; B initially holds S3. When S1 is rejected by A and applies to B, B replaces S3 with higher-priority S1. S3 then proceeds to other schools. The final outcome is S2 at A, S1 at B and S3 at C. This is stable with the specified priorities and is better for S1 than truthful Boston in this instance.

Under fixed school priorities, strict student preferences, standard capacity constraints and the usual student-proposing DA setting, truthful reporting is strategy-proof for students. This guarantee is not generally preserved by arbitrary modifications to priorities, constraints or matching with couples. No single student can profit by **unilaterally** misreporting in the standard model; do not confuse that with group strategy-proofness under every extension.

## 10.5 What should the policymaker evaluate?

Immediate acceptance may produce a different distribution of first-choice placements than DA, but this is not enough to identify social welfare. The Boston outcome is strategically sensitive: reported rankings might not be truthful. DA respects the modeled priorities and removes an individual reporting incentive, but the priority structure itself may be controversial and other assignments may improve rank metrics at the expense of priority compliance. Lottery fairness, geographic access, capacity, transport times, disadvantaged-group outcomes and family information requirements all matter.

**Self-check:** Is "more students received their first reported choice" sufficient evidence that an assignment rule is superior? **Answer:** No. Reports may be strategically distorted, and rank counts alone ignore priorities, differences in the value of schools, distributional effects and unassigned students.

**Primary study:** [Sönmez school-choice lecture/slides](https://www.tayfunsonmez.net/mini-course/); [MIT 14.147](https://ocw.mit.edu/courses/14-147-topics-in-game-theory-fall-2009/); [Cornell Tech assignments](https://networksmarketscornelltech.github.io/Spring2026/assignments/).

---
# G11 — House allocation, ownership rights and top trading cycles (Week 11)

## 11.1 Why an endowment changes the problem

In school choice, schools have seats and admissions priorities. In a **house-allocation economy**, agents may already **own** objects and can voluntarily swap them. A mechanism must account for property rights: the owner should not be made worse off than keeping the original object when participation is voluntary. This is **individual rationality relative to an endowment**, not merely receiving a positive value in an abstract utility scale.

A coalition is said to **block** an allocation if its members can reassign their own initial houses among themselves so that every member is weakly better off and at least one is strictly better off. An assignment is in the **core** if no coalition can block. Under strict rankings, the classic Shapley–Scarf housing market has a well-defined allocation generated by top trading cycles (TTC), which belongs to the core. The core is a particularly strong protection against voluntary coalitional departures.

## 11.2 Top trading cycles, step by step

In the classic housing-market version of TTC:

1. Each remaining agent points to the owner of their favorite remaining house, or equivalently to that house.
2. Each remaining house points to its current owner.
3. The resulting finite directed graph contains at least one directed cycle.
4. Every agent in every cycle receives the house they point to; remove the agents and their allocated houses.
5. Repeat with the remaining agents and houses until all are assigned.

The existence of cycles is guaranteed by finiteness: following outgoing arrows indefinitely must eventually revisit a node. Every participant in a cycle receives their most preferred object among those still available. Under the standard strict-preference, house-ownership assumptions, the procedure is Pareto efficient, individually rational relative to endowment and strategy-proof for individuals.

## 11.3 Worked three-person housing economy

Agents A, B and C own houses a, b and c respectively. Their strict preferences are:

| Agent | House ranking | Initial house |
|---|---|---|
| A | b, a, c | a |
| B | a, b, c | b |
| C | b, c, a | c |

In round one, A points to house b, owned by B; B points to house a, owned by A. Together they form a trading cycle. A receives b and B receives a. Those agents and houses are removed. C then receives the only remaining house c. A and B strictly improve, and C retains the endowment; all satisfy endowment IR.

Why might no coalition block? A and B already receive their favorite houses, so any improvement for either would require something unavailable under the coalition's initial ownership. C cannot obtain b using only house c once A and B have exchanged their two endowments, and cannot persuade A or B to abandon a favorite. The formal theorem generalizes this logic under its assumptions.

## 11.4 Do not confuse two TTC traditions

TTC is also used in **school-choice** models, but adaptations require translating school priorities into rights over seats or particular choice structures. There is no automatic mapping from school priorities to private ownership of schools. A school-choice TTC mechanism can have attractive incentive and efficiency properties but may differ from DA on whether it respects priorities and its definition of fairness. The theorem about the core of a classical housing market **cannot be imported unchanged** into every school-choice variant.

A useful institutional contrast is:

| Attribute | Two-sided DA | Classic housing TTC |
|---|---|---|
| Key entitlement | Acceptor preferences/priorities | Ownership of an object |
| Protection | No blocking pair / stability | No blocking coalition / core |
| Strategic guarantee | Standard proposer-side truthfulness | Standard individual strategy-proofness |
| Allocation choice | Tentative acceptances and rejections | Cycles of voluntary exchanges |
| Typical use | Matching applicants to institutions | Reallocation of owned indivisible goods |

**Self-check:** If agent A trades away their endowment in TTC, must they strictly prefer the new object? **Answer:** No; they must weakly prefer it. If their current house is their best remaining option, keeping it is consistent with the algorithm.

**Primary study:** [Sönmez Lecture 1, house allocation](https://www.tayfunsonmez.net/mini-course/); [MIT 14.147 one-sided matching](https://ocw.mit.edu/courses/14-147-topics-in-game-theory-fall-2009/).

---

# G12 — Kidney exchange, feasibility and matching with contracts (Week 12)

## 12.1 An allocation problem built from compatibility

Kidney exchange illustrates a market where transfers are not the organizing mechanism. A patient may have a willing but incompatible donor. Another patient–donor pair may have the reverse compatibility. A **directed compatibility graph** represents whether the donor in one pair can donate to the patient in another. A directed cycle indicates a collection of transplants in which every participating pair both gives and receives.

Clinical compatibility and ethics are part of the feasible set. For example, a center may limit cycle length because simultaneous operations become operationally complex. Non-directed altruistic donors can start exchange **chains**, which differ from cycles: a chain begins with a donor who does not require a kidney from another participant to complete the initial link. Logistics, crossmatch failures and timing can disrupt nominally feasible exchanges.

## 12.2 Weighted cycle packing

Let the set of permitted cycles (e.g., length two or three) be indexed by k. Assign each cycle an estimated weight reflecting a stated objective: number of transplants, priority-weighted transplants, quality-adjusted outcomes, or another defensible metric. Let a binary variable indicate whether cycle k is selected. Then a stylized clearing problem is

$$
\max_{z}\quad \sum_{k\in\mathcal C}w_k z_k
$$

subject to

$$
\sum_{k:\,i\in k}z_k\leq1\quad\text{for every patient–donor pair }i,
\qquad z_k\in\{0,1\}.
$$

The constraint ensures no pair is assigned to multiple exchanges. When there are operationally limited chain lengths or constraints on participating hospitals, the feasible-set description becomes richer. Non-directed donor chains can be represented by additional variables or a dedicated path formulation; they should not be forced into a cycle-only program.

## 12.3 Worked conflict between feasible cycles

Take four incompatible patient–donor pairs A, B, C and D. Directed compatibility links permit the two-cycle A → B → A and the three-cycle B → C → D → B. Both are medically feasible in the simplified graph, but they **share B**, so both cannot be executed simultaneously.

- With an objective equal to the **number of transplants**, selecting the three-cycle yields three instead of two.
- With clinical or equity weights, the two-cycle might have higher total priority-weighted benefit; a weighted objective could choose it.
- With failure risk, the objective may favor more robust combinations even if the deterministic nominal transplant count is lower.

If a cycle requires all operations to succeed and its independent link-success probabilities are given, the probability the entire cycle succeeds is the product of those probabilities. That independence assumption may be unrealistic. Chains with staged operations can achieve partial successes, so their expected-benefit computation differs from an all-or-nothing cycle.

## 12.4 Matching with contracts goes beyond simple preferences

In some markets participants value not only **who** they are matched to but also **on what terms**: contract length, wage, shift, service conditions, location or employment program. A contract specifies a worker, institution and terms. Institutions may choose **sets** of contracts, often subject to quotas and complementarities. Key properties of institutional choice functions—especially **substitutability**, together with other conditions in particular theorems—can make stable matching algorithms possible.

Complementarity can undermine stability. For example, a hospital may want two specialists only if they can be hired as a team; rejecting either one alone is not consistent with the standard responsive-choices assumptions. This is why practical matching design must first model the actual institution's admissible contract sets before using DA theorems.

## 12.5 The market-design loop is crucial

A deployed medical exchange system requires cooperation from hospitals, donor participation, standardized data, privacy, medical testing, logistics and credible rules. A mathematically efficient clearing algorithm with no participants or unreliable compatibility data delivers few transplants. The design process therefore alternates between theoretical models, operational constraints and measured behavior.

**Self-check:** Why is a stable matching algorithm not a substitute for the kidney-exchange cycle-packing problem? **Answer:** Exchange involves directed donor-to-patient compatibility and multi-pair cycles/chains with feasibility constraints, not merely bilateral preference pairs between two independent sides.

**Primary study:** [Sönmez kidney-exchange lecture and matching materials](https://www.tayfunsonmez.net/mini-course/); [Roughgarden Lecture 10](https://theory.stanford.edu/~tim/notes.html); [MIT 14.147](https://ocw.mit.edu/courses/14-147-topics-in-game-theory-fall-2009/).

---

# G13 — Dynamic and digital markets: thickness, congestion and trust (Week 13)

## 13.1 A static optimum may be a poor operational policy

Traditional assignments commonly assume all relevant participants are present at the same time. Yet workers and jobs, riders and drivers, buyers and sellers, and spare hospital capacities arrive continuously. A platform must decide **whether to match immediately, wait for better options, batch requests, or prioritize certain trades**. The answer depends on both market conditions and how the platform changes strategic behavior.

Three recurring design goals are:

- **Thickness:** enough agents participate simultaneously for useful options to exist.
- **Avoiding congestion:** the platform's rules prevent excessive negotiations, duplicate offers, bottlenecks or overwhelmed participants.
- **Trust and safety:** participants believe that counterparties and transactions are legitimate, and they can rely on enforcement.

The three goals can conflict. A more permissive marketplace can become thicker but less safe; a more selective market can build trust but become thin. A batch allocation can improve matching quality while increasing delays. The optimal rule is empirical and institution-specific, not a universal theorem about batching.

## 13.2 A simple dynamic matching objective

Let a prospective match between agents i and j have quality score q; let the matching decision be binary; and let each agent incur a waiting cost proportional to time until their assignment. A stylized social objective over a fixed simulation horizon is

$$
\max\quad
\sum_{(i,j)} q_{ij}x_{ij}
-c\sum_i t_i,
$$

subject to capacity and availability constraints. Here waiting costs and match-quality scores must be expressed in commensurable units or treated as parameters for sensitivity analysis. In a field application, matches may also have different service times, cancellation probabilities and externalities.

Increasing the batch length can improve the first term by considering more alternatives, while worsening the second term. If people leave or reject offers as they wait, a mechanism designed around a static model may mispredict realized performance.

## 13.3 Participation and ranking are part of the rule

Two-sided network effects arise when more participants on one side make the platform more attractive to another side. However, adding users does not automatically improve quality: capacity, congestion, search friction and adverse selection matter. Platforms often choose prices, commissions, subsidies, visibility rankings and recommendations to attract participants and steer choices.

Ranking is not neutral. If a platform preferentially displays certain offers, it changes the information agents see and therefore the matching game. Policies that maximize click-through or near-term conversion can distort longer-run welfare, participation, quality or equity. A rigorous analysis must make the platform objective explicit and consider strategic responses to position or reputation rules.

## 13.4 A useful simulation design

Generate a stream of arrivals and departures; assign each agent a latent valuation or preference; define feasible connections; and compare two mechanisms:

1. **Greedy immediate matching:** whenever possible, select the highest-quality currently feasible partner and match immediately.
2. **Periodic batch matching:** collect arrivals for a specified interval, then optimize assignment among those present.

Track matched share, match quality, delay, cancellation, exposure to the service, and distributional outcomes by agent type. Vary arrival intensity, time sensitivity, market imbalance and failure rates. If a batching policy wins only when arrival intensity is unusually high or waiting costs are low, that conditional result is a useful design insight.

**Self-check:** Can a larger pool of participants ever make a market harder to use? **Answer:** Yes. More participants can increase congestion, duplicate offers, screening costs or strategic competition. Thickness and congestion are distinct design dimensions.

**Primary study:** [Kominers–Teytelboym–Crawford](https://www.scottkom.com/assets/articles/Kominers_Teytelboym_Crawford_Invitation_to_Market_Design.pdf); [Easley–Kleinberg Chs. 15 and 17](https://www.cs.cornell.edu/home/kleinber/networks-book/); [Cornell Tech Networks and Markets](https://networksmarketscornelltech.github.io/Spring2026/lectures/).

---

# G14 — Measurement, distributional objectives and empirical evaluation (Week 14)

## 14.1 Distinguish the objectives before comparing mechanisms

Mechanism design often starts from a utilitarian welfare objective, while actual institutions must choose among several dimensions of performance. Consider school choice:

- **Assignment rate:** percentage of students assigned to an acceptable school.
- **First-choice rate:** share assigned to the first **true** preference, if true preferences are measured or credibly modeled.
- **Average preference rank:** an ordinal summary, not automatically a cardinal welfare measure.
- **Justified envy:** frequency of students with a priority-based claim against a more-preferred school's occupant.
- **Distributional access:** group-specific travel time, school quality, unassigned share, or distance from home.
- **Strategy robustness:** whether a rule encourages costly preference research or rank manipulation.

Those metrics can disagree. A higher first-choice rate may coexist with more unjustified outcomes for students who lose access to popular schools. A rule with zero justified envy may have worse average ranks under certain feasible preferences. Even definitions such as "fairness" should be decomposed into testable criteria and accepted institutional constraints rather than asserted as single objective truths.

## 14.2 Ex ante versus ex post fairness

**Ex post** analysis evaluates an actual realized allocation. **Ex ante** analysis asks how the rule distributes opportunities before lottery numbers, preferences or shocks are known. A random lottery may give equal ex ante chances but unequal ex post outcomes. Conversely, a policy that reduces observed ex post disparity in one group may change incentive or participation responses in ways that matter over repeated cohorts.

Mechanism comparison should hold fixed the policy-relevant information and feasibility conditions where possible. If mechanism A is evaluated using honest preferences and mechanism B using equilibrium strategic reports, differences in the data-generating processes may be appropriate, but they must be **described**. Do not use strategically reported preference rank as though it measured welfare for both mechanisms.

## 14.3 Causal inference enters the design cycle

Simulations reveal what follows from assumptions; administrative data reveal realized behavior under existing rules; experiments or natural experiments can help estimate the effect of changing the mechanism. A potential-outcomes estimand for participants assigned to mechanism A rather than B might be

$$
\tau =\mathbb E\big[Y_i(A)-Y_i(B)\big].
$$

The difficulty is that each unit generally reveals only one potential outcome, and markets often exhibit **interference**: changing rules for one participant affects others' outcomes. A naive difference in group means is not causal if the groups were selected into different rules or experienced different market conditions. Appropriate randomization, parallel-trends assumptions for difference-in-differences, discontinuity designs, or structural models may help, but each needs specific validity checks.

When there is interference, the treatment unit may be the market, school district, cohort or geographic cluster rather than the individual. Spillovers and general-equilibrium responses can make a local pilot's average effect differ from a full rollout's effect.

## 14.4 A prespecified stress-testing matrix

For a school-choice simulation, vary the preference environment (common rankings versus heterogeneous rankings), priorities (lottery versus geographic), capacities (scarce versus abundant), information (full knowledge versus noisy estimates), and behavior (truthful versus simple strategic misreports where allowed). For each combination, store at least matched share, rank-based outcomes, justified envy, and an equity measure.

Report means with simulation-based uncertainty and distributional quantiles, not just one chart or one lucky random seed. Explain whether uncertainty arises from Monte Carlo sampling, unknown model parameters, real sampling uncertainty or a mixture. These distinctions matter for credible policy claims.

**Self-check:** If DA performs better than Boston on average preference rank in a simulation with everyone reporting truthfully, have you proved DA is better in actual districts? **Answer:** No. You have demonstrated a conditional model-based comparison; real preferences, reporting incentives, priorities, constraints and outcomes must be measured or identified.

**Primary study:** [Sönmez minimalist market design and social-justice slides](https://www.tayfunsonmez.net/mini-course/); [Cornell Tech lectures](https://networksmarketscornelltech.github.io/Spring2026/lectures/); [MIT 14.147](https://ocw.mit.edu/courses/14-147-topics-in-game-theory-fall-2009/).

---

# G15 — Impossibility, robust design and what theorems actually rule out (Week 15)

## 15.1 Impossibility results are maps of tradeoffs

The strongest results in economic design are sometimes negative: no mechanism can satisfy a tempting collection of properties over an unrestricted domain. Such theorems are not reasons to abandon design. They help identify **which requirement must be relaxed** or which assumptions describe a tractable environment.

**Arrow's theorem** concerns the aggregation of ordinal rankings over at least three alternatives. Under unrestricted domain, Pareto unanimity, independence of irrelevant alternatives, and a collective ranking with suitable coherence, the rule must be dictatorial. This does not mean voting is worthless, and it does not apply unchanged when preferences are restricted to single-peaked rankings or another special domain.

**Gibbard–Satterthwaite** addresses deterministic, onto social-choice rules over at least three alternatives and unrestricted preferences. A strategy-proof rule must be dictatorial. It does not rule out all useful randomized procedures, monetary mechanisms, restricted preference domains or rules with weaker strategy properties. The assumptions matter more than the name of the theorem.

**Myerson–Satterthwaite** concerns efficient bilateral exchange with privately known buyer value and seller cost, under standard independent overlapping distributions, quasi-linear payoffs, Bayesian incentive and participation conditions and a budget-balance requirement. The theorem rules out simultaneously achieving all the specified goals. To see the economic force of the result, work through the special case below.

## 15.2 Worked bilateral-trade example: why gains from trade are not enough

There is one buyer with private value v and one seller with private cost c. The buyer and seller have independent uniform types on the unit interval. Efficient trade takes place exactly when buyer value at least equals seller cost.

The **expected efficient gains from trade** are

$$
\begin{aligned}
\mathbb E[(v-c)^+]
&=\int_0^1\int_0^v(v-c)\,dc\,dv\\
&=\int_0^1\frac{v^2}{2}\,dv
=\frac16.
\end{aligned}
$$

But the efficient rule also gives privately informed participants informational rents if truthful revelation is Bayesian incentive compatible. Conditional on buyer value v, efficient trade happens with probability v; therefore the buyer's IC envelope gives an interim utility with slope v. With nonnegative utility for the lowest buyer type, expected buyer information rent is at least

$$
\mathbb E[U_B(v)]
\geq\int_0^1\left(\int_0^v t\,dt\right)dv
=\int_0^1\frac{v^2}{2}\,dv=\frac16.
$$

Conditional on seller cost c, efficient trade happens with probability one minus c. The seller's IC envelope has derivative equal to the **negative** trade probability. Nonnegative interim utility for the highest-cost seller implies expected seller information rent of at least

$$
\mathbb E[U_S(c)]
\geq\int_0^1\left(\int_c^1(1-t)\,dt\right)dc
=\int_0^1\frac{(1-c)^2}{2}\,dc
=\frac16.
$$

The sum of rents required by IC and interim IR is at least one-third. Yet the total gains from trade available to divide among buyer, seller and intermediary are only one-sixth. A mechanism with no expected deficit cannot finance the required rents while trading efficiently for every buyer/seller type pair. The gap can be written as

$$
\underbrace{\mathbb E[U_B+U_S]}_{\geq 1/3}
>\underbrace{\mathbb E[(v-c)^+]}_{=1/6}.
$$

This calculation proves the incompatibility in the **specified uniform bilateral-trade environment** under the usual quasilinear Bayesian IC and interim IR assumptions and a nonnegative expected intermediary surplus. The general theorem extends beyond this particular calculation, but requires its own regularity and distributional hypotheses. The practical options include tolerating some lost trades, allowing subsidies, changing information/participation assumptions or settling for a simpler approximate outcome.

## 15.3 Simplicity and credibility are design objectives too

Some theoretically optimal rules require agents to report enormous valuation vectors, anticipate complex contingent outcomes, or trust sensitive data handling. Their strategic properties depend on sophisticated reasoning or accurate computation. A simple mechanism with slightly lower predicted welfare may be preferable if it is more transparent, robust to model misspecification, inexpensive to use and easier to enforce.

A robust design memo should explicitly separate:

- **Proven properties:** theorem under clearly stated hypotheses.
- **Modeled outcomes:** predictions from specified preferences, distributions, strategies and constraints.
- **Observed outcomes:** measured in credible data, with uncertainty and selection identified.
- **Normative choices:** which tradeoffs society or the institution wants to make.

**Self-check:** Does Gibbard–Satterthwaite show that random serial dictatorship is impossible? **Answer:** No. The named theorem concerns deterministic rules with its specified properties; randomization changes the object of analysis, although randomized rules have their own limits.

**Primary study:** [Easley–Kleinberg Ch. 23](https://www.cs.cornell.edu/home/kleinber/networks-book/); [Shoham–Leyton-Brown](https://www.masfoundations.org/download.html); [MIT 14.124 screening notes](https://ocw.mit.edu/courses/14-124-microeconomic-theory-iv-spring-2017/pages/study-materials/).

---

# G16 — Capstone: from a theorem to a defensible market-design recommendation (Week 16)

## 16.1 Example research question

**Default question:** "Under heterogeneous student preferences, school priorities and capacities, how do student-proposing DA and the Boston mechanism compare in assignment efficiency, justified envy, distributional outcomes and the incentives to misreport rankings?"

This question is deliberately bounded. You are not claiming one mechanism is morally or empirically universally superior. You are testing specified rules under a designed set of assumptions, and then explaining what evidence would be needed to move from a simulation to policy.

## 16.2 Define a transparent synthetic population

An example data-generating process has 300 students, eight schools, fixed school capacities totaling 300, and each student ranking all schools. Generate a latent utility for each student–school pair based on common school quality, student-to-school distance, and idiosyncratic taste:

$$
U_{is}=\alpha_i Q_s-\beta_i D_{is}+\varepsilon_{is}.
$$

Rank schools for each student by descending latent utility, breaking rare ties deterministically. Generate fixed school priority orders using a lottery, a proximity rule, or explicit policy groups. Capacities may be perturbed to study scarcity. Distinguish **preferences** (student choice) from **priorities** (school decision rule). Use at least two plausible preference environments rather than one arbitrary parameterization.

You may add student groups to explore unequal exposure to distance, capacity or priorities. Group parameters are simulation choices—not real demographic facts. Choose groups for analytical insight, not to make claims about actual people without data.

## 16.3 Implement and validate the mechanisms

Implement **DA** with tentative acceptance and **Boston** with irrevocable round-by-round acceptance. Always test trivial cases: one student/one school; complete capacity; no capacity; all students preferring the same school; one priority inversion; ties when the chosen convention allows them; and an instance where a DA seat changes hands.

The chapter G10 three-student example is a particularly valuable regression test: truthful Boston gives S1 school C, while truthful DA gives S1 school B. If your implementation cannot reproduce that case, do not trust large-scale summary charts.

**Optional third mechanism:** a carefully specified school-choice TTC variant. If priorities are not translated consistently into rights/ownership-like inputs and eligibility constraints, don't include the comparison. The simpler two-mechanism research design is preferable to an invalid three-mechanism comparison.

## 16.4 Report outcomes that answer different questions

At a minimum, compare the following for each mechanism and scenario:

| Metric | What it answers | Caveat |
|---|---|---|
| Assigned fraction | How well are seats filled? | Depends on outside options/eligibility and capacity. |
| First true preference share | How many get their highest-valued option? | Must use the **true** modeled preference, not a strategic report. |
| Average assigned rank | What is the typical position in an agent's ranking? | Ordinal convenience metric, not cardinal welfare. |
| 90th-percentile assigned rank | How poor are bad-tail outcomes? | Define handling of unassigned students. |
| Justified envy count | Are modeled school priorities violated? | Depends on priority and eligibility definitions. |
| Group-wise access | Are differences concentrated among groups? | Group definition can drive interpretation. |
| Gain from misreport | Does simple manipulation improve outcomes? | Sampling deviations does **not** establish an equilibrium. |
| Runtime | Is the algorithm operationally tractable? | Benchmark on declared hardware and problem sizes. |

Compare both **truthful-report baselines** and **behavioral scenarios**. In a Boston scenario, you might model applicants avoiding oversubscribed schools or try a set of unilateral alternative rankings against fixed rivals' reports. This is a sensitivity exercise, not a claim that the participants use a Bayes–Nash equilibrium. In DA with standard fixed priorities, a unilateral truthful-report guarantee makes the truthful baseline the central case.

## 16.5 A useful stress-test design

Run a factorial set of scenarios with different congestion, preference concentration, lottery or geographic priorities, and applicant information. For each scenario, use identical generated populations and priority draws under both mechanisms. These **paired** simulation draws reduce the variance of estimated differences. Repeat across sufficiently many seeds, report the distribution of differences, and diagnose outliers using small instances.

For a scalar outcome, the estimated conditional mechanism difference is the average paired difference:

$$
\widehat{\Delta}=\frac1K\sum_{k=1}^K
\left[Y_k(\mathrm{DA})-Y_k(\mathrm{Boston})\right].
$$

Here each k indexes the same underlying simulated environment under the two rules. The interpretation is **conditional on the synthetic environment and behavioral assumptions**. It is not a causal estimate for a real school district, and confidence intervals around Monte Carlo error do not address uncertainty over the model itself.

## 16.6 Suggested final paper structure (8–12 pages)

1. **Executive summary (one page):** research question, recommendation, strongest result and most important caveat.
2. **Institutional problem:** where scarce resources, priorities and incentives arise.
3. **Formal model:** agents, types/preferences, capacities, priorities, information and objectives.
4. **Mechanisms and proven properties:** algorithms, stable/IC claims and their assumptions.
5. **Simulation design:** data-generation process, seeds, behavior, alternative scenarios and tests.
6. **Results:** figures/table, conditional comparisons, distributions and robustness.
7. **Equity and implementation:** who gains/loses, transparency, data needs, complaints and gaming.
8. **Limitations and evidence plan:** how a pilot or administrative-data analysis could corroborate results.
9. **Conclusion and design choice:** what you recommend and why.

A credible conclusion may state that DA is preferable under the chosen priority-based stability and truthful-report goals, while acknowledging that another policy may pursue a different welfare criterion and that priority structures deserve their own democratic or institutional evaluation. It should **not** declare simulated rank advantages to be universal.

**Self-check:** What is the single most important difference between your final paper and an ordinary coding exercise? **Answer:** It makes a defensible institutional choice by combining formal properties, economic incentives, distributional and empirical interpretation, implementation feasibility and explicit uncertainty.

**Primary study:** Revisit [Sönmez](https://www.tayfunsonmez.net/mini-course/), [MIT 14.147](https://ocw.mit.edu/courses/14-147-topics-in-game-theory-fall-2009/), and [Cornell Tech homeworks](https://networksmarketscornelltech.github.io/Spring2026/assignments/); use [Roughgarden notes](https://theory.stanford.edu/~tim/notes.html) for computational guarantees.

---
# Appendix A — Theorem and assumption checklist

The first question when reading a mechanism-design result should be **"Under which assumptions?"** Use this as a reference card when checking your own proofs and code.

| Result | What it gives you | Essential conditions and what it does *not* say |
|---|---|---|
| Revelation principle | Outcomes of a selected equilibrium of an indirect mechanism can be reproduced by truthful play in a suitable direct mechanism. | Relies on the specified equilibrium concept and enforceability of the constructed rule; does not prove all equilibria truthful. |
| Single-parameter payment identity | Monotone allocation can be paired with appropriate IC payments; payments follow envelope integration. | Quasilinear utility, a scalar type and appropriate regularity; does not automatically cover multidimensional preferences. |
| Vickrey auction | Truthful bidding is weakly dominant in a sealed-bid second-price single-object private-value auction. | No bidder-specific externalities/budgets in the standard model; cannot be transferred to GSP or arbitrary environments unchanged. |
| VCG | Welfare-maximizing allocation and Groves transfers yield DSIC in a quasilinear, private-value environment. | Exact optimization and suitable feasible set; not generally exactly budget-balanced or computationally easy. |
| Revenue equivalence | Mechanisms with identical interim allocations and benchmark type rents have identical expected payments. | Single-parameter IC and corresponding assumptions; does not apply blindly to different reserves, participation or information. |
| Myerson optimal auction | Maximizing nonnegative virtual surplus yields expected revenue maximization under regular independent-private-value conditions. | Needs correct distribution, ironing if irregular, seller objective and feasibility; not a social-welfare optimum in general. |
| Gale–Shapley DA | Stable matching exists; proposer-optimal stable matching is found under standard strict-preference assumptions. | Preferences and acceptor choice structure matter; couples and complementarities require separate analysis. |
| Student-proposing DA | Strategy-proofness for students with fixed school priorities and ordinary capacities. | Does not assert that school priorities themselves are just, or that all distributional goals are satisfied. |
| Classic housing TTC | Endowment IR, Pareto efficiency, core allocation and individual strategy-proofness in the classical model. | Ownership/endowment and strict rankings are central; school-choice adaptations are different mechanisms. |
| Arrow / Gibbard–Satterthwaite | Strong limitations on collective ordinal rules with unrestricted domains. | Domain, number of alternatives, anonymity/dictatorship, deterministic choice and the stated axioms must be read carefully. |
| Myerson–Satterthwaite | Classical efficiency/IC/IR/budget-balance conflict in private-information bilateral trade. | Standard overlapping type-support and information conditions; does not show every trade mechanism must fail on every observed transaction. |

# Appendix B — Additional practice problems with worked solutions

Try each problem before reading its solution. The appendix reinforces the derivations without duplicating an entire copyrighted course problem set.

## Problem B1 — A screening menu

An agent's type is either low value 2 or high value 6. Consider two bundles with allocation quantities one-quarter and three-quarters. What range of differences in payment between the high and low bundles keeps both types willing to select their intended bundle? Does satisfying these constraints also guarantee participation?

**Solution.** The high bundle increases quantity by one-half. The low type should not prefer it; the high type should not prefer the low bundle. Therefore the difference in payments must lie between the low type's incremental willingness to pay and the high type's incremental willingness to pay:

$$
2\left(\frac34-\frac14\right)
\leq p_H-p_L\leq
6\left(\frac34-\frac14\right),
$$

or

$$
1\leq p_H-p_L\leq3.
$$

These **IC** restrictions do not guarantee IR. For example, adding a huge constant to both payments preserves the payment difference, and hence IC, but makes both bundles unattractive. You must also check the utility from intended selection against the outside option for each type.

## Problem B2 — A payment rule from allocation probability

Suppose the probability a bidder wins when reporting a value is equal to that report on the unit interval. Derive the normalized DSIC payment and truthful utility. Verify using a deviation.

**Solution.** The allocation rule is increasing and its integral is one-half the squared value. The payment identity yields

$$
p(v)=v^2-\int_0^v t\,dt=\frac{v^2}{2}.
$$

Truthful utility is

$$
U(v,v)=v^2-\frac{v^2}{2}=\frac{v^2}{2}.
$$

A type with true value v who reports r obtains

$$
U(v,r)=vr-\frac{r^2}{2},
\qquad\frac{\partial U(v,r)}{\partial r}=v-r.
$$

The unique interior optimum is the truthful report; the second derivative is negative and endpoints are handled by the same concavity argument.

## Problem B3 — First-price auction with three bidders

There are three independently and uniformly distributed risk-neutral bidder values on the unit interval and no reserve. Calculate the equilibrium bid for a bidder with value 0.9 and expected seller revenue.

**Solution.** The symmetric equilibrium shading fraction is two-thirds, so

$$
b(0.9)=\frac23(0.9)=0.6.
$$

The winning bid is two-thirds of the maximum value. Expected maximum of three uniform values is three-quarters. Hence

$$
\mathbb E[R]=\frac23\cdot\frac34=\frac12.
$$

Equivalently, the expected second-highest of three uniform values is one-half. The equality is a model-specific revenue-equivalence implication.

## Problem B4 — A nonuniform optimal reserve

One buyer's value has distribution on the unit interval with cumulative distribution equal to the square of value. Assume a density exists and the seller's reservation value is zero. Find the nonnegative-virtual-value threshold.

**Solution.** For positive values the density is twice the value, giving virtual value

$$
\phi(v)=v-\frac{1-v^2}{2v}
=\frac{3v^2-1}{2v}.
$$

It is strictly increasing on the positive support, so the regular optimal threshold solves the zero virtual-value condition:

$$
3v^2-1=0
\quad\Longrightarrow\quad
v=\frac1{\sqrt{3}}.
$$

Do not substitute the uniform reserve of one-half: this is a different value distribution.

## Problem B5 — VCG and a bidder's externality

Return to the two-item, three-bidder table from G05. Suppose bidder A reports a higher value for item X while all other values remain unchanged and the efficient allocation is still A–X and C–Y. Does A's pivot payment necessarily rise?

**Solution.** No. The Clarke pivot payment depends on the welfare of **other** agents with and without A. As long as the efficient assignments relevant to the two terms do not change, the calculation remains the same:

$$
p_A=17-9=8.
$$

This is the essential critical-payment intuition: if an agent could increase their price simply by reporting a higher valuation while keeping the allocation unchanged, truthful reporting would generally become less attractive.

## Problem B6 — Two different notions of fairness

A district has two schools with one seat each. Consider a rule that maximizes the number assigned their first-ranked school even when this leaves a high-priority student out of their preferred school. Is that rule stable? Is it necessarily Pareto inefficient?

**Solution.** It is not necessarily stable: stability requires checking whether a student both prefers another school and outranks the student assigned there, producing **justified envy**. The first-choice objective alone does not enforce priorities. But instability by itself does **not** establish Pareto inefficiency among students; instability and Pareto efficiency are logically different criteria. You need a complete preference and priority instance to judge either one conclusively.

## Problem B7 — Housing exchange and endowment rights

Consider the three-agent housing problem in G11. Could giving A house b, B house c and C house a be individually rational relative to endowments?

**Solution.** No. Agent B ranks house a first, their own house b second and c third. Giving B house c makes B strictly worse off than keeping the initial house b. This violates endowment IR even before checking whether the proposed assignment is efficient or blocked by a coalition.

## Problem B8 — Kidney exchange with competing cycles

Four patient–donor pairs admit a two-cycle involving A and B and a three-cycle involving B, C and D, with no other cycles. The clearinghouse wants to maximize the number of transplants and every cycle can be executed. Which option should it select? Would the answer necessarily be the same after adding clinical quality weights?

**Solution.** The cycles are not jointly feasible because they share B. Maximizing **count** selects the three-cycle, producing three transplants instead of two. Weighted benefit need not choose the same cycle; compare the sum of weights for each feasible cycle before drawing a conclusion. A count optimum is not automatically a clinically weighted optimum.

## Problem B9 — A simulated policy difference

In three **paired synthetic** markets, a performance score differs between DA and Boston by plus two, minus one and plus four units. Calculate the average mechanism difference. What can you conclude?

**Solution.** The mean paired difference is

$$
\widehat{\Delta}=\frac{2-1+4}{3}=\frac53.
$$

It is a descriptive mean for these three synthetic scenarios. With only three draws it has high simulation uncertainty; more importantly, it does not by itself generalize to actual school districts or prove any theorem about DA or Boston.

## Problem B10 — Impossibility in one sentence

A policymaker says: "We need an anonymous, deterministic, strategy-proof voting rule that chooses among any three or more options, always selects from the available options and never gives dictatorial control." Which mathematical warning applies, and what kinds of adjustments should the policymaker investigate?

**Solution.** Gibbard–Satterthwaite is the relevant warning if the rule is defined for **all unrestricted strict rankings** and is onto/nonimposing. Within that domain, deterministic strategy-proofness implies dictatorship; the proposed bundle of requirements is therefore incompatible. The policymaker can examine restricted preference domains, randomization, weakened incentive requirements or modified objectives—while analyzing each alternative's assumptions rather than assuming it escapes all impossibility results.

---

# Appendix C — Algorithm sketches, unit tests and reproducibility

## C.1 Student-proposing deferred acceptance: reference implementation

This Python implementation assumes **strict**, fully specified student preferences, school priorities containing every applicant, and nonnegative integer capacities. School priorities are fixed; there are no ties, couples or extra eligibility constraints.

```python
from collections import deque


def deferred_acceptance(student_preferences, school_priorities, capacities):
    """Return student -> assigned school (unassigned students are omitted)."""
    rank = {
        school: {student: pos for pos, student in enumerate(order)}
        for school, order in school_priorities.items()
    }
    held = {school: [] for school in capacities}
    next_choice = {student: 0 for student in student_preferences}
    queue = deque(student_preferences)

    while queue:
        student = queue.popleft()
        prefs = student_preferences[student]
        if next_choice[student] >= len(prefs):
            continue  # The student has exhausted acceptable options.

        school = prefs[next_choice[student]]
        next_choice[student] += 1
        candidates = held[school] + [student]
        candidates.sort(key=lambda s: rank[school][s])
        cap = capacities[school]
        held[school] = candidates[:cap]
        rejected = candidates[cap:]
        queue.extend(rejected)

    return {
        student: school
        for school, students in held.items()
        for student in students
    }


students = {
    "S1": ["A", "B", "C"],
    "S2": ["A", "B", "C"],
    "S3": ["B", "A", "C"],
}
priorities = {
    "A": ["S2", "S1", "S3"],
    "B": ["S1", "S3", "S2"],
    "C": ["S1", "S2", "S3"],
}
capacities = {"A": 1, "B": 1, "C": 1}
assignment = deferred_acceptance(students, priorities, capacities)
assert assignment == {"S2": "A", "S1": "B", "S3": "C"}
```

**Why the code matches the theory:** Previously held students can be displaced by higher-priority new applicants, and rejected students apply to the next acceptable school. Each candidate advances along a finite preference list, so the loop terminates. The order of keys in the resulting dictionary is immaterial.

**Suggested unit tests:** assignment count respects capacities; no student assigned twice; each assigned student listed the school as acceptable; randomized strict-priority instances have no justified envy; and DA reproduces the manipulation example in G10. Separately implement the Boston rule so accepted students never lose a seat.

## C.2 A generic stability checker (conceptual pseudocode)

```text
for each student i:
    assigned_i = assignment[i] or outside option
    for each school s strictly preferred to assigned_i:
        if s has a vacant acceptable seat:
            flag possible blocking claim
        else if an assigned student j at s has lower priority than i:
            flag justified envy / blocking claim
return stable if no blocking claim occurs
```

This logic assumes fixed priorities, responsive school choice and no other constraints. For complex reserves, quotas, or contracts, the notion of blocking and appropriate feasibility checks must be modified.

## C.3 Top trading cycles: conceptual pseudocode

```text
remaining_agents = initial agents
remaining_houses = initial houses
while remaining_agents:
    each agent points to their most-preferred remaining house
    each house points to its original owner (still present)
    locate every directed cycle of alternating agents and houses
    give each cycle agent the house they point to
    remove cycle agents and allocated houses
return allocation
```

The reference version assumes one house initially owned by each agent and all rankings strict. A school-choice adaptation is **not** this exact algorithm unless rights and feasibility have been explicitly translated.

## C.4 Minimum reproducibility package

Store the following in a capstone folder:

```text
capstone/
  README.md
  model_assumptions.md
  requirements.txt      # or renv.lock for R
  src/
    mechanisms.py
    simulation.py
    evaluation.py
  tests/
    test_hand_examples.py
    test_properties.py
  results/
    scenario_table.csv
    welfare_plot.png
    distribution_plot.png
  paper.md
```

Report the software version, package versions, random seeds, scenario definitions, tie-breaking conventions, and whether participants report preferences truthfully or strategically. Small, inspectable instances should accompany every large-scale algorithm.

---

# Appendix D — Where to go after the 16 weeks

**If the aim is academic research:** use the [MIT 14.147 reading and assignment framework](https://ocw.mit.edu/courses/14-147-topics-in-game-theory-fall-2009/) to select one specialized literature (school choice, one-sided assignment, matching with contracts, auctions). Replicate one theoretical proof and one quantitative or computational result from openly accessible original papers. A strong research habit is maintaining a spreadsheet or Markdown bibliography listing each paper's model, main theorem, identification strategy if empirical, and limiting assumptions.

**If the aim is public policy or consulting:** concentrate on the institutional design canvas, DA versus Boston, priority systems, evaluation, participant education and pilots. Draft a policy memo that translates formal properties into implementation costs and distributional impacts; include ethics and administrative-data constraints.

**If the aim is platforms and technology:** deepen the algorithmic side using [Roughgarden CS364A and CS364B](https://theory.stanford.edu/~tim/videos.html) and [Hartline](https://jasonhartline.com/MDnA/). Study combinatorial allocation, approximate truthfulness, online matching, network effects, experimentation and equilibrium computation. The core distinction is between a result guaranteed by the rule and a result expected from a behavioral model.

## Resource quick links

- [MIT OCW 14.124 — Study Materials (mechanisms, screening, optimal auctions)](https://ocw.mit.edu/courses/14-124-microeconomic-theory-iv-spring-2017/pages/study-materials/)
- [MIT OCW 14.124 — Lecture Notes](https://ocw.mit.edu/courses/14-124-microeconomic-theory-iv-spring-2017/pages/lecture-notes/)
- [MIT OCW 14.147 — Pathak's advanced market-design course](https://ocw.mit.edu/courses/14-147-topics-in-game-theory-fall-2009/)
- [Peter Cramton — Auctions and Market Design video archive](https://cramton.umd.edu/auctions-and-market-design/)
- [Tim Roughgarden — Lecture notes](https://theory.stanford.edu/~tim/notes.html) and [video lectures](https://theory.stanford.edu/~tim/videos.html)
- [Tayfun Sönmez — Matching and minimalist market-design mini-courses](https://www.tayfunsonmez.net/mini-course/)
- [Cornell Tech 2026 — Lecture materials](https://networksmarketscornelltech.github.io/Spring2026/lectures/) and [assignments](https://networksmarketscornelltech.github.io/Spring2026/assignments/)
- [Easley and Kleinberg — Free *Networks, Crowds, and Markets* draft](https://www.cs.cornell.edu/home/kleinber/networks-book/)
- [Shoham and Leyton-Brown — Free screen-view *Multiagent Systems* eBook](https://www.masfoundations.org/download.html)
- [Jason Hartline — *Mechanism Design and Approximation* manuscript, personal use](https://jasonhartline.com/MDnA/)
- [Kominers, Teytelboym and Crawford — *An Invitation to Market Design* preprint](https://www.scottkom.com/assets/articles/Kominers_Teytelboym_Crawford_Invitation_to_Market_Design.pdf)
- [Coursera *Game Theory II: Advanced Applications*](https://www.coursera.org/learn/game-theory-2) — optional and **not assumed to be free**

## Final reflection prompts

By the end of the course, you should be able to answer these questions without notes:

1. What is the designer controlling, and what is each participant choosing strategically?
2. What makes a rule BIC rather than DSIC, and what does individual rationality add?
3. When does the envelope theorem reduce IC to allocation monotonicity and an integration formula?
4. What externality does a VCG winner pay, and why can the calculation be computationally expensive?
5. Under which assumptions do first-price and second-price auctions raise the same expected revenue?
6. Why is a revenue-maximizing reserve not generally welfare maximizing?
7. Why does deferred acceptance create stable allocations, and on which side is reporting strategy-proof?
8. Why can immediate acceptance induce strategic preference rankings?
9. Why is classic TTC appropriate for endowments but not directly the same as school admission?
10. How do medical feasibility, participation and failure risk shape kidney-exchange design?
11. How can thickness and congestion cause a dynamic platform to require a different matching rule?
12. Which conclusions are proofs, which are simulations, and which are empirical or normative judgments?

**The overarching lesson:** Good market design is not the pursuit of a universally best mechanism. It is the disciplined selection and evaluation of rules within an explicit environment of information, incentives, objectives, feasibility and institutions.

---

*Original learning guide prepared to accompany the 16-week curriculum. Linked primary works remain the intellectual sources for deeper study; their use is governed by the respective authors' and publishers' terms.*
