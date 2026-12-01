# Marketing Mix Model: which channels bring new subscribers to a freemium TV platform?

**Did the money we put into paid search, paid social and display produce new subscriptions, and how should we split the budget next?**

In this project I built a Marketing Mix Model (MMM) in R for a TV streaming platform with two tiers: a **free, ad-supported tier** and a **paid subscription**. The model attributes both free registrations and paid subscriptions to each marketing channel, including the subscribers who first join for free and upgrade weeks later. I then turn the results into a budget recommendation.

The case is based on a real business problem. Company data is confidential, so the data here is **simulated** to reproduce the same patterns (seasonality, content premieres, flighted campaigns, the free-to-paid funnel). Because the true effects are known, I can also check whether the model recovers them.

| | |
|---|---|
| **Business question** | Which channels really produce new subscriptions, directly or through the free tier, and how should the budget be split? |
| **Data** | 104 weeks (2024–2025), one market (Spain), simulated |
| **Channels** | Paid search, paid social, display (programmatic + online video) |
| **KPIs** | Free registrations per week; new paid subscriptions per week (valued at lifetime value) |
| **Method** | Two-stage (nested) MMM: adstock + saturation, linear regression, grid search validated on 16 hold-out weeks, uncertainty from 1,217 plausible models |
| **Tools** | R (base R + ggplot2) |

---

## 1. Business context

A freemium TV platform has a harder attribution problem than a pure subscription business. People reach the paid tier in two ways:

```
                    ┌──────────────────────────────► Subscribes directly
 Ad (search,        │
 social, display) ──┤
                    └──► Registers free ──(weeks)──► Upgrades to subscription
                         (watches with ads)
```

If you only look at subscriptions in the same week as the spend, every channel that works through the free tier looks bad. If you only look at free registrations, you reward channels that bring people who never pay. The questions marketing needs answered are:

1. How many free users and how many subscribers does each channel **really** cause, beyond those who would come anyway (organic demand, seasonality, new content)?
2. How much of each channel's subscription effect comes **through the free tier**?
3. What does a new subscriber cost per channel, **on average and at the margin**?
4. With the same budget, what split between search, social and display brings the most subscribers?

## 2. Data

`data/weekly_tv_platform.csv`: one row per week.

| Column | Meaning |
|---|---|
| `free_registrations` | New free-tier accounts that week (KPI 1) |
| `new_subscriptions` | New paid subscriptions that week, from new users and from free users upgrading (KPI 2) |
| `search_spend` | Paid search, EUR. Always on, follows demand, spikes when a premiere is searched. Cut to 40% in weeks 60–67 (budget freeze) |
| `social_spend` | Paid social, EUR. 4-week campaigns, then 4 weeks at a low always-on level |
| `display_spend` | Display and online video, EUR. Bursts around premieres, low otherwise |
| `season` | Seasonal viewing index: high in winter, low in summer |
| `content_launch` | 1 in weeks with a tentpole premiere (new series season, big film, live football) |
| `black_friday` | 1 in Black Friday weeks (50% off the first 3 months) |

Total spend over 2 years: €10.6M (search €4.30M, social €3.62M, display €2.68M), about €102k a week.

## 3. Method

```
spend ──► adstock ──► saturation ──┬──► Stage 1: free registrations
          (carryover)  (diminishing │
                        returns)    └──► Stage 2: new subscriptions ◄── free pool (upgrades)
```

**Adstock: ads keep working after the week they run.** `theta` is the share of last week's effect that carries over.

```r
adstock <- function(x, theta) {
  out <- numeric(length(x)); carry <- 0
  for (t in seq_along(x)) { carry <- x[t] + theta * carry; out[t] <- carry }
  out
}
```

**Saturation: each extra euro buys less.** `K` is the (adstocked) spend at which a channel reaches half of its maximum effect.

```r
saturation <- function(x, K) x / (x + K)
```

**Two regressions, linked by the free pool.**

```r
# Stage 1: who registers for free?
lm(free_registrations ~ search_t + social_t + display_t + season + launch_effect)

# Stage 2: who subscribes? Directly from media, or by upgrading from the free pool
lm(new_subscriptions ~ search_t + social_t + display_t + free_pool +
                       season + launch_effect + black_friday)
```

`free_pool` is the adstock of free registrations: the recent free users who are still "warm" enough to upgrade. Its coefficient is the weekly upgrade rate. Each channel uses the same carryover and saturation shape in both stages, but has its own strength on free registrations and on direct subscriptions.

**Attribution.** A channel's subscriptions have two parts:

- **Direct**: its coefficient in stage 2 × its media pressure.
- **Via the free tier**: the free registrations it caused in stage 1, carried through the free pool, × the upgrade rate.

**Choosing `theta` and `K`.** I tried 9,216 combinations (theta and K for each channel, plus the free-pool carryover). For each one I fitted both stages on the first 88 weeks and scored them on the last 16, which the model never saw. I dropped any combination where media or the upgrade path had a negative effect. The best one became the main model. Every model within 10% of the best hold-out error (1,217 models) is kept as "plausible" and used to show how uncertain each result is.

## 4. Results

### The model fits well, including on unseen weeks

![Model fit](output/figures/01_fit.png)

R² is 0.96 for free registrations and 0.97 for subscriptions. The average error on the 16 hold-out weeks is 1.8% and 1.7%. The upgrade path is strongly significant: about 4.9% of the warm free pool upgrades each week, which means roughly **8% of free registrations end up paying**.

### About 6 in 10 new subscribers would have come anyway

![Decomposition](output/figures/02_decomposition.png)

| Driver | Share of free registrations | Share of new subscriptions |
|---|---|---|
| Base (organic, season, premieres, promo) | 63% | 61% |
| Paid search | 10% | 23% |
| Paid social | 21% | 11% |
| Display | 6% | 6% |

Content premieres are the biggest single driver outside media: each tentpole launch is worth around 3,000 extra free registrations and 430 extra subscriptions in its launch week, fading over the following weeks. Note the dip in paid search contributions in early 2025: that is the 8-week search budget freeze, and it gives the model a clean test of what search adds.

### Attribution: social's subscribers arrive through the free tier

![Attribution paths](output/figures/03_attribution_paths.png)

| | Paid search | Paid social | Display |
|---|---|---|---|
| Spend (2 years) | €4.30M | €3.62M | €2.68M |
| Free registrations driven | 137,300 | 297,600 | 94,000 |
| **Cost per free registration** | €31 | **€12** | €29 |
| Subscriptions, direct | 51,600 | 4,800 | 8,000 |
| Subscriptions, via free tier | 11,100 | 24,200 | 7,600 |
| **Total subscriptions driven** | **62,700** | **28,900** | **15,600** |
| Share via free tier | 18% | 83% | 49% |
| Cost per subscriber, direct only | €83 | €756 | €337 |
| **Cost per subscriber, full** | **€69** | **€125** | **€172** |
| ROI on LTV (subs €90 + free €4) | 1.44 | 1.05 | 0.66 |

This answers the attribution question directly:

- **Search** produces new subscribers, and most of them subscribe straight away. People search for a show and pay to watch it. It is the cheapest source of subscribers.
- **Social** is the engine of the free tier: it brings in more than twice as many free users as search, at €12 each. Judged on direct subscriptions it looks terrible (€756 per subscriber); once its free users upgrade, the cost falls to €125. Any attribution that ignores the free tier would cut social for the wrong reason.
- **Display** produced subscriptions, but too expensively: €172 per subscriber against a lifetime value of €90. Even with the ad revenue of its free users, it returns €0.66 per euro.

### Diminishing returns in all three channels

![Response curves](output/figures/04_response_curves.png)

Search keeps adding subscribers well beyond today's spend. Social and display flatten early.

### Average and marginal cost per subscriber

![Average vs marginal cost](output/figures/05_avg_vs_marginal_cost.png)

Budget decisions are about the **next** euro, so I also compute the marginal cost: what one more subscriber costs if each channel gets €10k more per week. The display whisker is cut at €400 on the chart; it reaches €708.

| | Paid search | Paid social | Display |
|---|---|---|---|
| Average cost per subscriber | €69 (€42–79) | €125 (€40–141) | €172 (€76–327) |
| **Marginal cost per subscriber** | **€109 (€103–139)** | **€268 (€178–291)** | **€276 (€150–708)** |

Ranges are the middle 90% of the plausible models. On average cost the ranges overlap, so the data cannot tell social and search apart with confidence. At the margin they do not overlap: **in every plausible model, search is the cheapest place for the next euro.**

#### How the marginal cost is calculated

With steady weekly spend `s`, adstock settles at `s / (1 − theta)`. I compute weekly subscriptions (direct + upgrades) at today's spend and at €10k more, and divide €10k by the difference. The free pool settles at `free / (1 − theta_free)`, so upgrades = upgrade rate × free / (1 − theta_free).

| Step | Paid search | Paid social | Display |
|---|---|---|---|
| Weekly spend today | €41,355 | €34,778 | €25,773 |
| Model settings (theta, K) | 0.3, €120k | 0.3, €50k | 0.7, €180k |
| 1. Saturation today | 0.330 | 0.498 | 0.323 |
| 2. Saturation at +€10k | 0.379 | 0.561 | 0.398 |
| 3. Extra free registrations | +201 | +381 | +218 |
| 4. Extra direct subscriptions | +76 | +6 | +18 |
| 5. Extra upgrades | +16 | +31 | +18 |
| 6. Extra subscriptions (4 + 5) | **+92** | **+37** | **+36** |
| 7. Marginal cost = 10,000 / extra | **€109** | **€268** | **€276** |

The full calculation is saved in [`output/marginal_cost_steps.csv`](output/marginal_cost_steps.csv).

### Same budget, more subscribers

![Budget split](output/figures/06_budget_split.png)

| Scenario | Search | Social | Display | Paid subscriptions / week |
|---|---|---|---|---|
| Today | 41% (€41k) | 34% (€35k) | 25% (€26k) | 1,065 |
| Optimal | 70% (€71k) | 21% (€21k) | 9% (€9k) | 1,149 |

Re-splitting the same €102k a week brings about **+85 subscriptions a week, around 4,400 a year, worth about €400k in lifetime value at no extra cost**. The size of the gain is uncertain (+15 to +126 a week across plausible models), but the direction is not:

- 100% of plausible models put more budget on search than today (optimal share 50–71%).
- 99% put less on display (optimal share 0–24%).
- 94% put less on social (optimal share 20–35%).

## 5. Recommendation

1. **Yes, the investment produced new subscriptions, but not equally.** Over two years paid media caused about 107,000 new subscriptions (39% of the total) and 529,000 free registrations (37%). Search caused the most subscribers and at the lowest cost.
2. **Move budget into search**, from around 41% to 60–70% of the paid budget. It is the cheapest channel for the next subscriber in every plausible model.
3. **Keep social, but judge it on the free tier.** Measure it on free registrations and on upgrades over the following weeks, not on same-week subscriptions. It is the most efficient way to grow the free audience, which feeds ad revenue and future subscribers.
4. **Cut display back to a supporting role around premieres.** At current levels it does not pay back. Before cutting it fully, run a geo holdout test, because its spend moves with premieres and the model may under- or over-credit it (see limitations).
5. **Don't simply raise the total budget.** At today's spend, the next €10k returns less than €10k in lifetime value in every channel (search €0.91, social €0.49, display €0.41 per euro). Re-splitting is worth more than spending more.

## 6. Does the model recover the truth?

Because the data is simulated, I can compare the model's attribution with the true effects.

| Total subscriptions caused (2 years) | Paid search | Paid social | Display |
|---|---|---|---|
| True | 73,500 | 40,100 | 11,800 |
| Main model | 62,700 | 28,900 | 15,600 |
| Plausible range (middle 90%) | 54,700–103,100 | 25,700–90,600 | 8,200–35,200 |
| True cost per subscriber | €59 | €90 | €226 |

The point estimates are off by 15–32%, but every true value sits inside the plausible range, and the **ranking and the decisions are the same as in the truth**: search cheapest, display above LTV, social mostly through the free tier. This is why I report ranges and base the recommendation on what all plausible models agree on.

## 7. Limitations and next steps

- **Weakly identified saturation.** Many curve shapes fit almost equally well, so the size of each channel's effect is uncertain (see the ranges). I would calibrate the model with experiments before large moves: a geo holdout for display and a search on/off test.
- **Display is confounded with premieres.** Display bursts around launches, so the model has to separate the premiere effect from the display effect with little independent variation. Controls for launches help, but an experiment is the real fix.
- **Search follows demand.** Search spend rises when people already look for the platform. I control for season and premieres, and the budget freeze gives some clean variation, but search could still be over-credited in peak weeks.
- **The upgrade path is modelled at the aggregate level.** I assume free users from every channel upgrade at the same rate. With user-level data I would estimate the upgrade rate per acquisition channel; social users might upgrade less than search users.
- **Lifetime values are assumptions** (€90 per subscriber, €4 per free user). Ideally they come from cohort data, split by channel, including churn.

## How to run

```r
install.packages(c("ggplot2", "scales"))
```

```bash
Rscript R/run_all.R
```

| Script | What it does |
|---|---|
| `R/00_functions.R` | Adstock, saturation, response curves, decomposition |
| `R/01_simulate_data.R` | Simulates the 104 weeks and saves the true parameters |
| `R/02_fit_model.R` | Grid search, two-stage model, decomposition, check against the truth |
| `R/03_roi_and_budget.R` | Attribution, ROI, marginal cost, budget split, uncertainty |
| `R/04_charts.R` | Charts in `output/figures/` |
