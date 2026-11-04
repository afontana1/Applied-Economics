# Financial Risk Analysis Guide

> **Quantify what can go wrong, test the assumptions, and explain uncertainty.** This cross-course analytical reference combines ECON 233 portfolio statistics and asset pricing, ECON 235 cash-flow, valuation, and financing risk, and ECON 236 derivative sensitivities, full revaluation, and model validation. The examples are for graduate self-study; they are **not** executable trading advice, regulatory risk measures, or real market quotes.

[← Graduate Finance](README.md) · [Risk-management guide](risk-management-guide.md) · [Finance I](Econ%20233%20-%20Finance%20I/README.md) · [Corporate Finance](Econ%20235%20-%20Corporate%20Finance/README.md) · [Financial Engineering](Econ%20236%20-%20Financial%20Engineering/README.md)

## Learning outcomes

You should be able to:

1. Map positions and corporate cash flows to **risk factors, scenarios, horizons, currencies and units**.
2. Calculate portfolio volatility, covariance contributions, beta, tracking error, drawdown, VaR and expected shortfall, with appropriately limited interpretations.
3. Analyze operating and financing downside using **FCFF, cash-flow-at-risk (CFaR), liquidity runway, DSCR and covenant headroom**.
4. Estimate sensitivities to spot, volatility, yield-curve nodes and credit changes, and compare **Greek approximations with full derivative repricing**.
5. Build historical, hypothetical, and reverse stress tests, including **joint shocks, basis, funding, margin and counterparty deterioration**.
6. Backtest and challenge data, model parameters, valuation algorithms and statistical estimates; communicate the results as **decision evidence**.

**What this guide does not do:** It does not set an institution's appetite, approve hedges, or specify who has trading authority. Those decisions belong in the [risk-management guide](risk-management-guide.md). Analysis establishes the risk evidence; governance decides the response.

## 1. The measurement contract: specify before calculating

Every reported number needs an **as-of date, position or cash-flow perimeter, base currency, horizon, loss sign convention, pricing/return convention, model, confidence level (if any), and source/quality of data**. Use an explicit economic quantity: mark-to-market value, total return, earnings, FCFF, cash on hand, a debt-service shortfall, or cash collateral requirement.

| Object | Example units | Most relevant questions |
|---|---|---|
| Portfolio return | Decimal or % per period | How uncertain is market value relative to a benchmark? |
| Monetary loss | USD over 1 day, 1 month or 1 year | How severe could loss be over a specified holding period? |
| Operating cash flow or FCFF | USD per quarter / fiscal year | Can operations fund investment and financing? |
| FX transaction exposure | EUR payable, USD/EUR quote, settlement date | How many USD will the contractual foreign-currency cash flow require? |
| Rate risk | USD per bp (DV01), or cash interest per reset | Which curve nodes or floating resets matter? |
| Option risk | USD per underlying unit, volatility point, time or rate | How does value change when multiple drivers move? |
| Funding / collateral | USD cash by date, including stress peak | Can the institution fund the hedge or debt even if the economic hedge works? |

Use **simple total returns** consistently for a standard covariance model; do not accidentally combine log returns, prices, unequal intervals, or different currencies. For derivatives, notional is a reference for payoff calculation—not value-at-risk.

## 2. Portfolio risk: covariance, factors and shortfall

For an asset-return vector with estimated covariance matrix $\Sigma$ and portfolio weights $\mathbf w$:

```math
\sigma_p^2=\mathbf w^\top\Sigma\mathbf w,\qquad \sigma_p=\sqrt{\mathbf w^\top\Sigma\mathbf w}.
```

Marginal and Euler contributions to modeled portfolio volatility (for $\sigma_p>0$) are:

```math
\mathrm{MRC}_i=\frac{(\Sigma\mathbf w)_i}{\sigma_p},\qquad
\mathrm{RC}_i=w_i\mathrm{MRC}_i,\qquad
\sum_i\mathrm{RC}_i=\sigma_p.
```

A high **standalone volatility** holding can have a small or negative marginal effect on portfolio risk because correlation and hedges matter. Check for negative weights, gross leverage, missing assets, covariance positive semidefiniteness and sampling stability.

For a benchmark return $R_b$ and portfolio return $R_p$, active risk is:

```math
\mathrm{TE}=\sqrt{\operatorname{Var}(R_p-R_b)}.
```

For a simple one-factor market model:

```math
\beta_i=\frac{\operatorname{Cov}(R_i,R_M)}{\operatorname{Var}(R_M)}.
```

Beta measures **systematic market sensitivity**, not total portfolio loss. Expand to multivariate traded or statistical factors when appropriate; include factor-definition, sample, standard error and regime-stability diagnostics. Track **concentration, drawdown, turnover, liquidity and leverage** alongside volatility. A realized maximum drawdown is path- and sample-dependent, not a maximum possible future loss.

## 3. Tail risk: VaR and expected shortfall

Let $L$ be a **monetary loss** over a specified horizon, positive for a loss, and let $Q_u(L)$ be its quantile at probability $u$. For confidence level $\alpha$:

```math
\operatorname{VaR}_{\alpha}(L)=Q_{\alpha}(L),\qquad
\operatorname{ES}_{\alpha}(L)=\frac{1}{1-\alpha}\int_{\alpha}^{1}Q_u(L)\,du.
```

For continuous losses, expected shortfall equals the conditional mean above the VaR threshold. The quantile-integral definition also handles discrete distributions and probability masses correctly. **VaR is a threshold, not a maximum loss**; ES is a modeled tail average, not a worst-case bound.

| Approach | Basic method | Strength | Limitation |
|---|---|---|---|
| Historical simulation | Revalue current positions under an aligned historical set of risk-factor changes | Preserves observed co-movement without a normality assumption | Limited crises, stale data, changing regimes and exposures |
| Parametric / delta-normal | Use mean, covariance and normal quantiles for approximately linear P&L | Fast, interpretable, analytically tractable | Misses skew, heavy tails, jumps and nonlinear options |
| Monte Carlo | Specify joint factor process; simulate and revalue claims/cash flows | Flexible factor and payoff structure | Distribution, calibration, dependence and coding/model risk |
| Filtered / bootstrapped histories | Adjust volatility or resample observed changes | Adds some nonstationarity or sampling diagnostics | May still omit unobserved structural breaks |

**Illustrative normal-model calculation** for portfolio value $V$, mean return $\mu_h$ and return volatility $\sigma_h$ at the **same horizon**:

```math
\operatorname{VaR}_{\alpha}\approx V\left(z_{\alpha}\sigma_h-\mu_h\right),\qquad
\operatorname{ES}_{\alpha}\approx V\left(\frac{\phi(z_{\alpha})}{1-\alpha}\sigma_h-\mu_h\right).
```

Here $z_{\alpha}=\Phi^{-1}(\alpha)$ and $\phi$ is the standard-normal density; these formulae assume approximately normal linear portfolio returns with loss $L=-VR$. Avoid unqualified square-root-of-time scaling, especially for autocorrelation, options, illiquidity, or regime changes. Distinguish **market risk horizon** from **liquidation and funding horizon**.

**Backtesting:** date-align forecasts with realized outcomes without look-ahead; count and investigate VaR exceedances, assess clustering and regime dependence, and compare ES estimates against realized tail observations with appropriate statistical caution. A small number of breaches alone does not validate a model. Run a challenger method and describe omitted risk factors.

## 4. Financial statement, valuation and corporate cash-flow risk

Use an internally consistent definition of unlevered free cash flow (with adjustments for nonoperating items where required):

```math
\mathrm{FCFF}=\mathrm{EBIT}(1-T)+\mathrm{D\&A}-\mathrm{CapEx}-\Delta\mathrm{NWC}.
```

A downside model should drive sales, margins, working capital and capex **jointly**, rather than applying independent arbitrary haircuts to the output. For operating cash flow $C$ and a lower-tail quantile $Q_{1-\alpha}(C)$, one common shortfall definition is:

```math
\mathrm{CFaR}_{\alpha}=E[C]-Q_{1-\alpha}(C).
```

State whether the reference is expected cash flow, budget, zero, or **cash required for debt service**. Unlike a trading book's VaR, CFaR concerns the distribution of an operating or financing cash-flow measure over a business-relevant horizon and may use a different sign convention.

To move from cash-flow risk to **financial viability**, build a time-indexed cash waterfall: beginning unrestricted cash + receipts – operating payments – capex – taxes – interest – principal – hedge premium/margin + available committed borrowing (subject to conditions) = ending available cash.

| Corporate test | Calculation / question | Interpretation limit |
|---|---|---|
| NPV downside | Revalue incremental project cash flows under coherent scenarios and appropriate discounting | A negative scenario NPV is not necessarily an immediate liquidity crisis |
| Liquidity runway | Minimum available cash and date of first deficit | Depends on borrowing availability, cash restrictions and payment timing |
| DSCR | Cash available for debt service / scheduled principal and interest | Definitions are covenant-specific; match numerator and debt schedule |
| Interest coverage | EBIT / cash interest, as defined for the analysis | EBITDA-based covenant ratios are not cash equivalents |
| Debt maturity wall | Principal and refinancing needs by date | Refinancing rate, spread and market access differ from rate-only shocks |
| CFaR and breach probability | Quantile shortfall and frequency of cash/covenant breaches | Highly dependent on demand, prices, cost dependence and structural breaks |

**Valuation consistency:** FCFF is normally discounted using a suitable unlevered/enterprise capital cost such as a justified WACC under its assumptions; FCFE is associated with cost of equity. Match currency, real/nominal basis, horizon and financing policy. Do not treat a higher discount rate and a lower modeled cash flow as two independent penalties for exactly the same risk. Compare sensitivity to WACC, terminal growth and forecast economic drivers separately.

## 5. Derivative sensitivity and curve-risk analysis

For a derivative with value $V$ and changes in underlying price $S$, implied volatility $\sigma$, time $t$ and rate $r$, a local approximation (assuming defined Greek conventions) is:

```math
\Delta V\approx\Delta\,\Delta S
+\tfrac12\Gamma(\Delta S)^2
+\nu\,\Delta\sigma
+\Theta\,\Delta t
+\rho\,\Delta r.
```

This is a *local* approximation; large moves, changes in volatility smile, exercise behavior and cross-Greeks require **full revaluation**. Define theta sign/time convention and whether vega/rho are quoted per unit or per percentage point.

For a bond under an approximately parallel yield change (consistent yield convention):

```math
\frac{\Delta P}{P}\approx-D_{\mathrm{mod}}\Delta y+\tfrac12\mathcal C(\Delta y)^2.
```

A positive dollar DV01 magnitude is approximately $P D_{\mathrm{mod}}10^{-4}$ for a small one-basis-point increase (the **signed** price change for a rate rise is negative). Curve positions require key-rate DV01 or node-level repricing; **parallel duration misses twists and butterflies**. Floating-rate debt analysis additionally needs contractual resets, floors, caps, reference index, credit spread and repricing dates.

For a correlated spot/futures cross-hedge, with equal price-change units and matched horizon, the minimum-variance statistical hedge ratio is:

```math
h^*=\frac{\operatorname{Cov}(\Delta S,\Delta F)}{\operatorname{Var}(\Delta F)}.
```

**Contract count** must adjust this ratio for exposure amount, futures contract size, FX unit conventions and hedge direction. Minimum variance is not automatically minimum expected cost. For an option portfolio, distinguish delta-neutral from gamma/vega-neutral, and include transaction costs, financing, margin, and rebalance frequency.

## 6. Scenarios, stress tests and reverse stress tests

**Sensitivity analysis** moves one input and is useful for diagnosis. **Scenario analysis** moves several economically linked variables. **Stress testing** asks whether a severe but coherent state threatens the objective. **Reverse stress testing** starts from failure—e.g., cash below zero or a covenant breach—and solves for the shock combination that causes it.

A compact scenario library for this curriculum:

| Scenario | Joint risk-factor changes | Outcomes to recompute |
|---|---|---|
| Equity and credit sell-off | Equity gap, widened spreads, higher equity–credit correlation, reduced depth | Portfolio full-revaluation loss, tracking error, liquidity |
| Inflation / rates shock | Short and long rates move differently; bond–equity correlation changes | Key-rate DV01, funding expense, leverage, corporate NPV |
| Foreign-currency input squeeze | EUR strengthens; input costs rise; demand slows; credit tightens | FX invoice, FCFF, cash gap, hedged cost, margin needs |
| Commodity disruption | Spot and futures diverge; input price rises; production volume falls | Basis-adjusted procurement cost, operating margin, working capital |
| Volatility and jump shock | Spot gap plus implied volatility/skew changes | Option full price, Greek approximation error, hedge slippage |
| Funding freeze | Margin demand rises, asset-sale proceeds fall, lender availability shrinks | Peak daily cash need, runway, forced-sale loss, covenant breach |
| Counterparty deterioration | Hedge provider spread widens during adverse underlying move | Credit exposure, replacement cost, collateral and wrong-way risk |

For each scenario, record **shock definition and units**, **factor dependence**, **calculation or repricing method**, **probability label** (if any), **loss/cash-flow/collateral outcome**, **limits breached**, and **alternative assumptions**. Stress scenarios do not automatically have credible probabilities. Avoid adding scenario losses when they already share the same underlying shock.

## 7. Credit, liquidity, and model risk: measurement beyond price volatility

A simple specified-horizon expected credit loss approximation is:

```math
\mathrm{EL}\approx\mathrm{PD}\times\mathrm{LGD}\times\mathrm{EAD}.
```

PD, LGD and EAD need consistent horizon, exposure, recoveries, collateral and netting assumptions. Model **concentration and correlated defaults**, not only independent issuer losses. For derivative counterparties, replacement cost, future exposure, margin frequency, netting enforceability and wrong-way risk matter. The approximation above is not a derivative price or a measure of unexpected tail credit loss.

A **liquidity stress** models market exit *and* cash timing: liquidation depth and spreads; initial/variation margin; option premium and settlements; treasury cash needs; assets pledged; committed facility conditions and refinancing access. Report both final economic P&L and **peak intraperiod funding deficit**. A successful price hedge can still fail operationally due to margin calls.

**Model validation tests:**

- Reconcile data, missing observations, splits/dividends, currency quotes and timestamp alignment.
- Use train/validation/test splits or rolling-origin backtests to avoid look-ahead and overfitting.
- Test monotonicity, no-arbitrage bounds, put–call parity, and price/Greek finite-difference consistency where applicable.
- Verify cash-flow conservation, discounting, interest accrual and unit conversions with hand-calculated examples.
- Compare analytical, tree, Monte Carlo and finite-difference results, stating discretization, convergence error and standard error.
- Stress unstable covariance estimates, factor regressions, correlations and nonstationary volatility; report scenario coverage gaps.
- Log assumptions, code version, independent reviewer, overrides and limitations; do not present toy simulation outputs as tradable prices.

## 8. Reproducible analysis workflow

A complete workpaper has the following structure:

1. **Question and perimeter:** value, risk owner, positions/contracts/cash flows, base currency and decision date.
2. **Inputs and conventions:** dated market returns or prices, quote direction, rates/curves, calendars, corporate operating drivers, positions and liabilities.
3. **Base case:** independently reconciled P&L or FCFF and instrument values.
4. **Risk factors:** exposure vector, covariance/factor model, Greek ladder, rate nodes and contractual repricing dates as appropriate.
5. **Risk measures:** volatility and contributions, beta/tracking error, VaR/ES, CFaR, DSCR, sensitivity or credit metrics—not indiscriminately all of them.
6. **Stress engine:** historical shock replay, hypothetical joint scenarios and one reverse-stress threshold.
7. **Checks:** unit tests, alternate valuation, model/data uncertainty, realistic liquidity and implementation assumptions.
8. **Interpretation:** confidence, known blind spots, limit relevance and a link to a response decision in the [management guide](risk-management-guide.md).

**Mandatory quality controls:** no mixing daily and annualized volatility without conversion; no FX-quote inversion errors; no mixing real cash flows with nominal rates; no reporting shortfall without a horizon; no false precision for tail probabilities; no use of risk-neutral probabilities for physical loss forecasting without a justified transformation.

## 9. Worked financial case: FX payable and floating debt

**All numbers below are deliberately hypothetical teaching assumptions**, not observed market quotes or predictions. A U.S. company must pay **EUR 10 million in six months** for equipment. Use **USD per EUR** throughout. Assume a 6-month forward rate of **1.12 USD/EUR**, and a EUR call option with a **1.12 USD/EUR strike** costing an upfront premium of **0.025 USD/EUR**. Ignore the premium's financing/time value and transaction costs *for this comparison only*.

Unhedged cost = EUR notional × future spot. Forward cost = EUR notional × 1.12. With the call, the exercise-dependent cost plus premium is:

```math
\mathrm{USD\ cost}_{\mathrm{call}}
=10{,}000{,}000\min(S_T,1.12)+250{,}000.
```

| Six-month USD/EUR spot, $S_T$ | Unhedged invoice (USD m) | Forward (USD m) | Purchased EUR call, incl. premium (USD m) |
|---|---:|---:|---:|
| **1.00** | 10.00 | 11.20 | 10.25 |
| **1.12** | 11.20 | 11.20 | 11.45 |
| **1.25** | 12.50 | 11.20 | 11.45 |

**Interpretation:** The forward locks the invoice at USD 11.20m under the assumed contract, while the purchased call caps the invoice at USD 11.45m inclusive of the assumed premium and retains savings if the euro weakens. This table does **not** calculate discounted hedge values, counterparty risk, accounting outcomes, future margin, or an economically optimal hedge fraction. Compare the costs with the project budget and liquidity constraint.

Now assume **USD 20 million of floating-rate debt**, with annualized reference-rate interest that can reset. A **200-basis-point increase sustained for one year** raises interest expense by approximately USD **0.40 million**, before spread changes, amortization, floors, hedges or precise day count:

```math
\Delta\mathrm{Interest}\approx20{,}000{,}000\times0.02\times1
=400{,}000\ \mathrm{USD}.
```

In a combined stress, EUR/USD rises to 1.25, rates rise 200 bp, sales volumes fall, and input margins compress. Reforecast FCFF, annual and intraperiod debt service, DSCR, minimum unrestricted cash, investment NPV, option/forward settlement, collateral requirements and the resulting residual cash gap. **Do not add the USD 0.40m directly to six-month financing costs** without adjusting the period and repricing schedule. The [risk-management guide's case](risk-management-guide.md#8-worked-cross-course-case-imports-and-floating-rate-debt) turns these measurements into a decision and control process.

## 10. Cross-course twelve-week analysis progression

| Weeks | ECON 233 analytical focus | ECON 235 analytical focus | ECON 236 analytical focus | Required output |
|---|---|---|---|---|
| **1–3** | Return conventions, covariance and downside distributions | Statement quality, dated debt and cash flows, downside FCFF | Cash-flow/curve conventions, forward and futures payoff | Audited input sheet and exposure map |
| **4–6** | Efficient frontier, factor beta, constrained risk | NPV switching values, WACC, DSCR and coverage | Swaps, binomial hedges, nonlinear payoffs | Sensitivity ladder and independent checks |
| **7–9** | Out-of-sample factor/model evaluation, attribution | Refinancing, payout and probabilistic project stress | Physical vs risk-neutral assumptions, Greeks and dynamic hedging | Quantified errors, uncertainty and hedge P&L |
| **10–12** | VaR/ES, correlated stress and benchmark loss | CFaR, FX/rate/credit exposure and liquidity runoff | Full revaluation, key-rate sensitivities, margin and model validation | Risk dashboard with scenario/reverse-stress report |

## 11. Capstone output and acceptance standards

Create a reproducible risk-analysis pack for a multi-asset portfolio **or** a cross-border project/hedge book, then show how it connects across the other two courses. Minimum required outputs:

| Required item | Acceptance standard |
|---|---|
| Risk-factor inventory | Exposure and unit mapping; positions or cash flows reconcile to source |
| Base model | Recomputed from raw/detailed data; conventions documented; at least one independent check |
| Statistical or sensitivity risk | Appropriate measure, horizon, parameters and calibration caveats |
| Tail and scenario analysis | VaR/ES *or* CFaR as appropriate, three coherent stresses and one reverse stress |
| Financial viability | Cash/settlement timing, leverage, covenant/DSCR or collateral impact when relevant |
| Model validation | At least one alternative method, out-of-sample/stability or convergence diagnostic, and logged exceptions |
| Decision-ready report | Comparison against risk appetite; clear residual risks, uncertainties and link to actionable options |

**Risk report template**

> **As of / perimeter / currency:** [date, positions and cash flows]. **Decision question:** [what choice this analysis informs]. **Baseline:** [values and cash forecast]. **Metrics:** [definitions, horizons, confidence and methods]. **Main stress:** [joint shocks and estimated loss, cash, collateral and covenant headroom]. **Reverse stress:** [failure threshold and minimum driver combination]. **Validation:** [alternate checks, test failures and uncertainties]. **Conclusion:** [what is known, not known, and what the risk owner should consider].

## Source boundaries and related material

The scope and learning path are synthesized from the [ECON 233 guide](Econ%20233%20-%20Finance%20I/README.md), [ECON 235 guide](Econ%20235%20-%20Corporate%20Finance/README.md), and [ECON 236 guide](Econ%20236%20-%20Financial%20Engineering/README.md), including their proposed labs and capstones. Historical, simulation and sensitivity methodologies here are educational and contingent on stated assumptions. For limits, authority, hedge selection and monitoring, continue to the [risk-management guide](risk-management-guide.md).
