# =============================================================================
# 03 - Attribution, ROI, marginal cost and budget scenarios
# -----------------------------------------------------------------------------
# A subscriber is worth far more than one month's fee: they pay every month
# until they cancel. A free user is worth the ad revenue they generate.
# We therefore value results at lifetime value (LTV).
# =============================================================================

source("R/00_functions.R")
m    <- readRDS("output/model.rds")
d    <- m$data
dec  <- m$dec
best <- m$best

LTV_SUB  <- 90    # EUR net revenue per subscriber over their lifetime (assumption)
LTV_FREE <- 4     # EUR ad revenue per free registration over its lifetime (assumption)
STEP     <- 10000 # "what does the next EUR 10k per week buy?"

spend_cols <- paste0(CHANNELS, "_spend")
avg_spend  <- colMeans(d[spend_cols]); names(avg_spend) <- CHANNELS
total      <- sum(avg_spend)

# Budget split grid: every way to split the same total, in 1% steps
g <- expand.grid(search = seq(0, 1, 0.01), social = seq(0, 1, 0.01))
g <- g[g$search + g$social <= 1 + 1e-9, ]
g$display <- 1 - g$search - g$social

# ---- Curves for one set of model settings -------------------------------------------
curves_for <- function(p, m1, m2) {
  b1 <- coef(m1); b2 <- coef(m2)
  lapply(setNames(CHANNELS, CHANNELS), function(ch) {
    th <- p[[paste0("theta_", ch)]]; K <- p[[paste0("K_", ch)]]
    function(s) channel_response(s, th, K, b1[[paste0(ch, "_t")]], b2[[paste0(ch, "_t")]],
                                 b2[["free_pool"]], p$theta_free)
  })
}
total_subs <- function(cv, shares) Reduce(`+`, lapply(CHANNELS, function(ch)
  cv[[ch]](total * shares[[ch]])$subs))

# ---- Everything we want to know, for ONE set of model settings -----------------------
evaluate <- function(p) {
  dd <- build_data(d, p)
  m1 <- lm(m$f_free, data = dd); m2 <- lm(m$f_subs, data = dd)
  dc <- decompose(dd, m1, m2, p$theta_free)
  cv <- curves_for(p, m1, m2)
  split <- total_subs(cv, g)
  out <- c()
  for (ch in CHANNELS) {
    tot <- sum(dc[[paste0("direct_", ch)]]) + sum(dc[[paste0("upgrade_", ch)]])
    r0 <- cv[[ch]](avg_spend[[ch]]); r1 <- cv[[ch]](avg_spend[[ch]] + STEP)
    out[paste0("free_", ch)]   <- sum(dc[[paste0("free_", ch)]])
    out[paste0("subs_", ch)]   <- tot
    out[paste0("cps_", ch)]    <- sum(d[[paste0(ch, "_spend")]]) / tot
    out[paste0("mcost_", ch)]  <- STEP / (r1$subs - r0$subs)
    out[paste0("best_", ch)]   <- g[[ch]][which.max(split)]
  }
  out["gain"] <- max(split) - total_subs(cv, as.list(avg_spend / total))
  out
}

# ---- 1. Main model: attribution over 2 years ------------------------------------------
att <- data.frame(channel = unname(LABELS[CHANNELS]),
                  spend   = sapply(spend_cols, function(c) sum(d[[c]])))
att$free_regs   <- sapply(CHANNELS, function(ch) sum(dec[[paste0("free_", ch)]]))
att$direct_subs <- sapply(CHANNELS, function(ch) sum(dec[[paste0("direct_", ch)]]))
att$upgrade_subs <- sapply(CHANNELS, function(ch) sum(dec[[paste0("upgrade_", ch)]]))
att$total_subs  <- att$direct_subs + att$upgrade_subs
att$share_free  <- att$free_regs / sum(d$free_registrations)
att$share_subs  <- att$total_subs / sum(d$new_subscriptions)
att$upgrade_pct <- att$upgrade_subs / att$total_subs
att$cost_per_free        <- att$spend / att$free_regs
att$cost_per_sub_direct  <- att$spend / att$direct_subs     # "same-week, direct only" view
att$cost_per_sub         <- att$spend / att$total_subs      # full view
att$roi <- (att$total_subs * LTV_SUB + att$free_regs * LTV_FREE) / att$spend
rownames(att) <- CHANNELS

base_share_free <- sum(dec$free_base) / sum(d$free_registrations)
# Base subscriptions = organic direct + upgrades from organic free users
upgrade_media   <- sum(att$upgrade_subs)
base_share_subs <- 1 - sum(att$total_subs) / sum(dec$subs_fitted)

# ---- 2. Main model: marginal cost (what the NEXT euro buys) --------------------------
cv_main <- curves_for(best, m$m1, m$m2)
marg <- do.call(rbind, lapply(CHANNELS, function(ch) {
  r0 <- cv_main[[ch]](avg_spend[[ch]]); r1 <- cv_main[[ch]](avg_spend[[ch]] + STEP)
  data.frame(channel = LABELS[[ch]], weekly_spend = avg_spend[[ch]],
             theta = best[[paste0("theta_", ch)]], K = best[[paste0("K_", ch)]],
             adstock_now = avg_spend[[ch]] / (1 - best[[paste0("theta_", ch)]]),
             saturation_now = pressure(avg_spend[[ch]], best[[paste0("theta_", ch)]],
                                       best[[paste0("K_", ch)]]),
             saturation_plus10k = pressure(avg_spend[[ch]] + STEP,
                                           best[[paste0("theta_", ch)]], best[[paste0("K_", ch)]]),
             subs_now = r0$subs, subs_plus10k = r1$subs,
             extra_free = r1$free - r0$free,
             extra_direct = r1$direct - r0$direct, extra_upgrade = r1$upgrade - r0$upgrade,
             extra_subs = r1$subs - r0$subs,
             marginal_cost_per_sub = STEP / (r1$subs - r0$subs))
}))
rownames(marg) <- CHANNELS

# ---- 3. Main model: budget split (same total budget) ------------------------------------
g$weekly_subs <- total_subs(cv_main, g)
today_shares  <- as.list(avg_spend / total)
current <- total_subs(cv_main, today_shares)
opt     <- g[which.max(g$weekly_subs), ]

# ---- 4. How sure are we? Repeat for every plausible model ---------------------------------
cat("Evaluating", nrow(m$plausible), "plausible models...\n")
unc <- as.data.frame(t(sapply(seq_len(nrow(m$plausible)),
                              function(i) evaluate(m$plausible[i, ]))))
ranges <- sapply(unc, quantile, probs = c(0.05, 0.95))   # middle 90% of plausible models

dir.create("output", showWarnings = FALSE)
write.csv(transform(att, spend = round(spend)), "output/attribution.csv", row.names = FALSE)
write.csv(marg, "output/marginal_cost_steps.csv", row.names = FALSE)
saveRDS(list(att = att, marg = marg, g = g, current = current, opt = opt,
             today_shares = today_shares, total = total, avg_spend = avg_spend,
             base_share_free = base_share_free, base_share_subs = base_share_subs,
             LTV_SUB = LTV_SUB, LTV_FREE = LTV_FREE, unc = unc, ranges = ranges,
             cv_main = cv_main),
        "output/results.rds")

# ---- Print ---------------------------------------------------------------------------
cat(sprintf("\nBase share: free registrations %.1f%%, subscriptions %.1f%%\n",
            100 * base_share_free, 100 * base_share_subs))
print(data.frame(channel = att$channel, spend = round(att$spend),
                 free = round(att$free_regs), direct = round(att$direct_subs),
                 upgrade = round(att$upgrade_subs), subs = round(att$total_subs),
                 sh_free = round(att$share_free, 3), sh_subs = round(att$share_subs, 3),
                 upg_pct = round(att$upgrade_pct, 2), cpf = round(att$cost_per_free, 2),
                 cps_direct = round(att$cost_per_sub_direct), cps = round(att$cost_per_sub),
                 roi = round(att$roi, 2)))
cat("\nMarginal cost (+EUR 10k/week):\n")
print(transform(marg[, c("channel", "weekly_spend", "saturation_now", "extra_free",
                         "extra_direct", "extra_upgrade", "extra_subs",
                         "marginal_cost_per_sub")],
                weekly_spend = round(weekly_spend), saturation_now = round(saturation_now, 3),
                extra_free = round(extra_free), extra_direct = round(extra_direct),
                extra_upgrade = round(extra_upgrade), extra_subs = round(extra_subs),
                marginal_cost_per_sub = round(marginal_cost_per_sub)), row.names = FALSE)

cat(sprintf("\nBudget split (total EUR %s per week):\n", round(total)))
cat(sprintf("  Today:   search %.0f%% / social %.0f%% / display %.0f%% -> %.0f paid subs/week\n",
            100 * today_shares$search, 100 * today_shares$social, 100 * today_shares$display, current))
cat(sprintf("  Optimal: search %.0f%% / social %.0f%% / display %.0f%% -> %.0f paid subs/week (+%.0f)\n",
            100 * opt$search, 100 * opt$social, 100 * opt$display, opt$weekly_subs,
            opt$weekly_subs - current))
cat("\nMiddle 90% across plausible models:\n"); print(round(ranges, 3))
cat("\nShare of plausible models where the optimal split has...\n")
cat("  more search than today: ", round(mean(unc$best_search  > today_shares$search), 3), "\n")
cat("  less social than today: ", round(mean(unc$best_social  < today_shares$social), 3), "\n")
cat("  less display than today:", round(mean(unc$best_display < today_shares$display), 3), "\n")
cat("  search cheapest at margin:", round(mean(unc$mcost_search < pmin(unc$mcost_social, unc$mcost_display)), 3), "\n")
