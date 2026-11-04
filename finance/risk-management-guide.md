# Financial Risk Management Guide

> **Decide which risks to accept, reduce, transfer, or avoid—and make the decision governable.** This cross-course guide integrates portfolio policy (ECON 233), corporate treasury and enterprise risk (ECON 235), and derivatives, hedging, and institutional controls (ECON 236). It is a **proposed self-study and implementation framework**, not a claim about an official UCSC syllabus, a regulatory standard, or a substitute for institution-specific policy.

[← Graduate Finance](README.md) · [Quantitative risk-analysis guide](risk-analysis-guide.md) · [Finance I](Econ%20233%20-%20Finance%20I/README.md) · [Corporate Finance](Econ%20235%20-%20Corporate%20Finance/README.md) · [Financial Engineering](Econ%20236%20-%20Financial%20Engineering/README.md)

## Learning outcomes

By the end of this guide, you should be able to:

1. Translate an investment mandate or corporate objective into an explicit **risk appetite**, measurable limits, and decision rights.
2. Build an **exposure register** linking economic risk factors to cash flows, valuations, owners, horizons, and available responses.
3. Separate risks that can be **diversified or hedged** from liquidity, basis, counterparty, model, strategic, and operational risks that remain.
4. Compare **unhedged, natural-hedge, derivative-hedge, and operational alternatives** using total economics, funding needs, and stress outcomes—not hedge notional alone.
5. Establish controls for data, models, execution, collateral, documentation, independent review, and breaches.
6. Communicate a defendable **risk decision**, contingency plan, and monitoring process to an investment committee, CFO, or board.

**Division of labor:** This guide asks *what policy or action follows from the evidence?* The [risk-analysis guide](risk-analysis-guide.md) asks *how do we measure exposure and uncertainty, stress a position, and test a model?* Use them together; neither replaces the other.

## 1. One control cycle across three courses

| Stage | Key question | Required artifact | ECON 233 / 235 / 236 emphasis |
|---|---|---|---|
| **1. Define objective** | What is at risk: wealth, a benchmark, FCFF, debt service, or a hedge book? | Mandate; decision horizon; base currency | IPS / corporate plan / risk mandate |
| **2. Identify exposure** | Which risk factor changes which economic outcome? | Exposure register and position inventory | Factor and concentration / operating, FX and funding / Greeks and curves |
| **3. Measure** | How large is the exposure under plausible and severe states? | Base-case, distribution and scenario analysis | Volatility and tails / CFaR and cash runway / full revaluation |
| **4. Set appetite and limits** | How much loss or cash need can be tolerated? | Approved metrics, limits, triggers and exceptions | Tracking-error or drawdown budget / minimum liquidity and covenant headroom / sensitivity, credit and margin limits |
| **5. Select response** | Accept, avoid, reduce, diversify, transfer, or hedge? | Decision comparison with economics and residual risk | Rebalance / change financing or operating policy / trade derivatives |
| **6. Execute and control** | Who approves, trades, verifies, reconciles and funds the decision? | Authority matrix, controls and evidence | Investment operations / treasury / middle office and collateral |
| **7. Monitor and escalate** | What changed; when do we reconsider? | Risk dashboard, breach log and contingency action | Performance drift / liquidity deterioration / Greeks, valuations and margin calls |

A risk measure is **not** a risk policy. For example, a one-day 99% VaR may inform trading limits, but it cannot by itself determine whether a manufacturer can meet a debt payment during a multimonth demand collapse.

## 2. Shared financial-risk taxonomy

| Risk | Transmission mechanism | Monitor with | Illustrative response / residual limitation |
|---|---|---|---|
| **Market / factor** | Equity, FX, commodity, credit-spread, and rate changes reprice holdings or operating cash flows | Beta, factor loadings, sensitivity ladders, scenario loss | Diversify, rebalance, hedge; correlations and exposures change |
| **Concentration / basis** | Too much exposure to one issuer, sector, factor, curve node, or imperfect hedge | Name/sector limits, tracking error, spot–futures basis | Diversify, use better-matched instruments; residual basis remains |
| **Credit / counterparty** | Default, downgrade, delayed settlement, or failure of hedge provider | PD/LGD/EAD assumptions, exposures, collateral, concentrations | Credit standards, limits, collateral, netting; wrong-way risk remains |
| **Market liquidity** | A position cannot be sold or hedged near modeled marks | Bid–ask, depth, stressed liquidation costs, days to liquidate | Smaller positions, buffers, longer execution windows; gaps remain |
| **Funding / collateral** | Cash, credit lines, or variation margin unavailable when due | Cash runway, committed facilities, margin stress, maturity ladder | Liquidity reserve, term financing, collateral planning; facilities can fail |
| **Leverage / refinancing** | Losses are amplified; debt rolls at adverse spreads | Gross/net exposure, coverage ratios, DSCR, refinancing gaps | Lower leverage, stagger maturity, protect covenants; market access remains uncertain |
| **Business / operational** | Demand, supply, input costs, outages, fraud, or process failure | Operating scenarios, concentration, key control incidents | Diversify suppliers, flexible capacity, insurance, process controls |
| **Model / data** | Incorrect assumptions, data, calibration, code, or valuation conventions | Reconciliation exceptions, validation tests, backtesting and overrides | Independent validation, conservative overlays, challenger models |
| **Governance / conduct** | Weak incentives, inappropriate authority, poor disclosures | Breaches, overrides, conflicts and independent review | Approval limits, segregation of duties, audit trail and escalation |

**Keep four exposures distinct:** (1) underlying *economic exposure*, (2) *contractual notional and payoff*, (3) *reported accounting result*, and (4) *funding or collateral cash requirement*. A hedge can protect one while worsening another.

## 3. Define a risk appetite before selecting a hedge

Start from the decision-maker's real constraint. An investment portfolio may have a funded-status or benchmark-shortfall target. A company may prioritize debt service, survival cash, cost certainty, or the ability to continue a project. A derivatives desk may prioritize capital, stressed P&L, counterparty exposure, and immediately available liquidity.

Build a risk-appetite statement with these fields:

| Field | Document explicitly |
|---|---|
| Objective | Investment growth, liability funding, project NPV, financing continuity, or client mandate |
| Horizon and reporting currency | Daily trading, quarterly cash plan, contract settlement date, multi-year investment |
| Primary limits | Examples: tracking error, maximum concentration, minimum unrestricted cash, debt-service coverage, aggregate DV01, counterparty exposure |
| Early-warning trigger | A level *inside* the hard limit that prompts an investigation or reduction |
| Stress tolerance | Specific combined shocks and the maximum acceptable resulting cash need or loss |
| Responsible owner | Person or function authorized to monitor, decide and act |
| Breach response | Notification, trading pause, hedge resize, draw on liquidity, board escalation |
| Reapproval cadence | At least after a material exposure, forecast, market, or financing change |

Do **not** import an arbitrary threshold from another portfolio or company. Illustrative numbers must be labeled assumptions; calibrate real limits to liabilities, resources, mandates, policy, and applicable rules.

## 4. Exposure register: the linking document

Maintain one row per *economic* exposure, not one row per trade. This avoids treating hedging instruments as the purpose of risk management.

| ID | Objective / exposed cash flow | Driver and sign | Horizon / currency | Gross and net exposure | Baseline and severe loss / cash need | Current control / hedge | Limit, trigger and owner | Residual risk |
|---|---|---|---|---|---|---|---|---|
| FX-01 | Import equipment payable | EUR/USD rises → USD cost rises | 6 months / USD | EUR 10m payable, net of verified offsets | See [worked case](#8-worked-cross-course-case-imports-and-floating-rate-debt) | Candidate EUR forward or call | Treasury; approved budget and liquidity trigger | Volume/timing mismatch, bank and collateral risk |
| IR-01 | Interest on floating-rate debt | Reference rate rises → interest cash paid rises | Quarterly resets / USD | Principal, repricing dates and spread | Parallel and curve-shock cash cost | Fixed-rate borrowing, swap or cap | Treasurer; DSCR and cash-buffer trigger | Credit spread, basis and margin |
| PF-01 | Multi-asset investment portfolio | Joint equity, duration and credit shocks | 1 year / portfolio base currency | Asset, issuer and factor positions | Drawdown, ES and forced-sale cash | Position, leverage and liquidity limits | Portfolio manager and independent risk review | Regime change and estimation error |

For every entry, attach a **data source, calculation as-of date, instrument or cash-flow identifier, assumptions, model owner and approval date**. Update the register when exposures change, not merely on a fixed calendar.

## 5. Choose a response with the full economics visible

A structured hedge decision should follow this order:

1. **Avoid** an unacceptable activity or change timing/scale if exposure cannot be funded.
2. **Reduce / naturally offset** the underlying exposure: local-currency sourcing, matched receipts/payments, pricing clauses, shorter commitments, flexible operating capacity, debt maturity adjustment.
3. **Diversify** concentrations where genuine diversification exists; do not assume stressed correlation stays at its historical average.
4. **Transfer or hedge** the remaining priced exposure: forwards, futures, options, swaps, caps, insurance or contractual risk sharing.
5. **Accept and budget** the residual risk explicitly when the expected cost, constraints, or inability to replicate make full transfer unattractive.

| Instrument / method | Main benefit | Main cost and residual concern |
|---|---|---|
| **Forward / fixed-price contract** | Locks a defined settlement price/quantity | Gives up favorable moves; credit, rollover, liquidity and volume mismatch |
| **Futures** | Liquid standardized hedge in some markets | Daily variation margin and basis/expiry mismatch |
| **Purchased option / cap** | Bounds specified adverse outcomes while retaining favorable outcomes | Upfront premium, exercise conditions, volatility-dependent price and potential basis |
| **Swap** | Alters fixed/floating or currency cash-flow exposure | Counterparty, collateral, credit-spread, index and termination risks |
| **Operational or natural hedge** | Can reduce economic exposure without a derivative | Implementation lag, strategic inflexibility and imperfect offsets |
| **Diversification / lower leverage** | Reduces concentration or forced-sale risk | Opportunity cost, imperfect crisis diversification |

**Hedge comparison standard:** show costs *and* benefits over the same horizon, currency and accounting/economic basis. Include bid–ask, premium or carry, fees, collateral requirements, settlement timing, tax considerations if modeled, hedge effectiveness, and residual basis/volume risk. Do not double-count a hedge benefit by altering both projected cash flows and the discount rate for the same risk.

## 6. Controls, approvals, and monitoring

**Separation of duties.** Ideally, the risk owner proposes, a designated authority approves, execution records the trade, an independent function verifies valuation and limits, and treasury confirms ability to settle. Smaller organizations can use compensating review controls when full separation is impractical.

**Minimum control checklist**

- **Data:** define source, timestamp, bid/mid/ask, currencies, day counts, total return versus price return, and missing-value handling.
- **Valuation:** reconcile key positions to independent marks; reproduce curve, forward, option, and cash-flow calculations with a second method when feasible.
- **Exposure:** reconcile legal entities, bank accounts, debt schedules, portfolio holdings and derivative notionals; document natural offsets and netting eligibility.
- **Trading:** record mandate, hedge objective, notional, maturity, direction, counterparties, authority, and expected cash flows before execution.
- **Liquidity:** run a funding schedule for margin, premium, debt service, and operating cash; do not use mark-to-market profit as a substitute for accessible cash.
- **Model risk:** record assumptions, alternative models, numerical error, data history, failed tests, and the owner of any conservative overlay.
- **Oversight:** escalate breaches, policy exceptions, valuation disputes, and expired hedge coverage; preserve a dated decision log.

A monitoring dashboard should display *actual vs approved limit*, *distance to early warning*, *base and stressed outcomes*, *liquidity/collateral usage*, and *action owner*. Report risk by factor and cash-flow period as well as by instrument. Suggested cadence: daily for margin-sensitive derivatives, regularly with portfolio rebalancing, and at each meaningful corporate forecast or debt reset; increase frequency during stress.

### Breach and contingency protocol

1. **Confirm the data and scope** without dismissing a credible breach as a model artifact.
2. **Contain additional exposure:** pause new risk, preserve settlement and cash access, and assess immediate cash calls.
3. **Escalate** to the approved decision-maker with current facts, uncertainty, and proposed alternatives.
4. **Act** according to the policy: hedge/resize, reduce positions, seek funding, change operations, or request an explicitly time-limited exception.
5. **Document and retest** the post-action risk, including new basis, counterparty, collateral or concentration exposures.

## 7. Unified twelve-week risk progression

This table links to the *proposed* 12-week learning plans in the three course READMEs. It is a shared study sequence, not an assertion that these were assigned course tasks.

| Week | ECON 233: portfolio policy | ECON 235: corporate policy | ECON 236: hedge / institution controls | Evidence of mastery |
|---|---|---|---|---|
| 1 | Contract and liquidity inventory | Cash-flow quality and statement controls | Contract conventions | Common exposure glossary |
| 2 | Return and currency conventions | Debt maturity and repricing | Curve and DV01 inventory | As-of-dated measurement sheet |
| 3 | Distribution and downside tolerance | Downside FCFF and cash runway | Forward/futures hedge mechanics | Baseline risk register |
| 4 | Leverage and concentration limits | NPV exposure and project flex | Swap and financing hedges | Draft appetite and limits |
| 5 | Robust estimation and turnover | WACC/project-risk sensitivity | Option structures and premium policy | Alternatives comparison |
| 6 | Factor crowding / beta risk | Debt covenants and DSCR | Binomial hedging / discrete model risk | Week-6 review and exception log |
| 7 | Backtest governance and bias | Refinancing and maturity ladder | Physical versus pricing assumptions | Data/model validation sheet |
| 8 | Cross-asset concentration | Payout sustainability | Greek exposures and valuation checks | Factor-based risk dashboard |
| 9 | Benchmark and attribution controls | Scenario-weighted project risk | Hedge rebalancing and slippage | Scenario/hedge-effectiveness note |
| 10 | IPS and liquidity policy | Treasury FX/rate risk policy | Independent model checks | Approved hedge-decision memo |
| 11 | Tail risk and rebalancing response | ERM and contingency financing | Full stress, collateral and counterparty | Risk-committee pack |
| 12 | Investment recommendation | Board investment / funding decision | Pricing-and-hedging defense | Integrated risk decision and residual-risk statement |

## 8. Worked cross-course case: imports and floating-rate debt

**Teaching assumptions, not live prices:** A U.S. company must pay **EUR 10 million in six months** for project equipment and has **USD 20 million floating-rate debt**. Its operating cash generation depends on sales volume and costs. Treasury is evaluating a EUR purchase forward, a purchased EUR call, and pay-fixed financing protection.

**Analysis first.** The [risk-analysis example](risk-analysis-guide.md#9-worked-financial-case-fx-payable-and-floating-debt) compares the FX cash cost at three hypothetical terminal spot rates and estimates a one-year interest cash sensitivity. It also requires a combined sales/FX/rate shock, not a collection of unrelated one-variable sensitivities.

**Policy choice.** If the equipment amount and date are committed, a forward can fix the USD invoice but eliminate benefit from EUR depreciation. A call can cap the spot-dependent invoice at the strike plus premium while retaining favorable spot outcomes. The choice depends on the *approved cash budget*, payment certainty, premium affordability, collateral, credit terms, and the value of flexibility. A swap may stabilize the reference-rate component of interest but does **not** necessarily fix the lender's credit spread or protect demand-side FCFF.

**Approval packet:** (1) linked project/treasury exposure register; (2) unhedged, forward, option, and partial-hedge cash-flow table; (3) combined-demand/FX/rate liquidity stress; (4) risk limit and financing-covenant tests; (5) hedge accounting treatment only if explicitly supported; (6) named owner and escalation path; (7) scenario-dependent residual-risk statement. The decision may be to **partially hedge and keep a liquidity buffer**, not automatically hedge 100%.

## 9. Deliverables and quality checks

A complete risk-management submission contains:

| Artifact | Acceptance test |
|---|---|
| **Risk appetite and mandate** | Goal, currency, horizon, tolerance, hard/soft limits, accountable owner and approval date stated |
| **Risk register** | Every material risk tied to an economic exposure and a measurable outcome; includes residual risk |
| **Hedge / action decision memo** | At least two credible alternatives; consistent economics, liquidity implications and authority |
| **Contingency and escalation plan** | Early-warning trigger, responsibility, available cash/funding and next decision documented |
| **Risk dashboard** | Current exposure, as-of date, stressed outcomes, limit headroom, exceptions and trend |
| **Independent control evidence** | Checked calculations, reconciliations, model limitations and dated approvals |

**One-page decision memo template**

> **Decision requested:** [action and authority]. **Objective / constraint:** [cash-flow, portfolio or financing goal]. **Exposure:** [direction, amount, horizon and currency]. **Evidence:** [base, stress and model uncertainty; reference to the risk-analysis workpaper]. **Options:** [do nothing, reduce, natural hedge, derivative, or financing change, including total economics]. **Recommendation:** [selected action, hedge fraction and rationale]. **Limits and funding:** [hard/soft triggers, margin and liquidity headroom]. **Residual risk / escalation:** [what still fails, owner and review date].

## Source boundaries and further study

This guide synthesizes the learning outcomes, 12-week plans, and capstones in the [Finance I](Econ%20233%20-%20Finance%20I/README.md), [Corporate Finance](Econ%20235%20-%20Corporate%20Finance/README.md), and [Financial Engineering](Econ%20236%20-%20Financial%20Engineering/README.md) READMEs. Portfolio VaR/ES and factor methods, FCFF/CFaR and debt capacity, and derivative Greeks, collateral, and stress testing are taught in more detail in the companion [risk-analysis guide](risk-analysis-guide.md). Risk appetites and limit examples are educational; financial decisions require current data, legal terms, and organization-specific review.
