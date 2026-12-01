# =============================================================================
# 02 - Fit a two-stage ("nested") Marketing Mix Model
# -----------------------------------------------------------------------------
# Stage 1  free_registrations ~ search + social + display + season + premieres
# Stage 2  new_subscriptions  ~ search + social + display     (direct path)
#                               + free_pool                   (upgrade path)
#                               + season + premieres + Black Friday
#
# free_pool = adstock of free registrations: the recent free users who are
# still "warm" and may upgrade. Its coefficient is the weekly upgrade rate.
# A channel's TOTAL effect on subscriptions = its direct effect
#   + (free users it brought in, stage 1) x (upgrade rate, stage 2).
#
# Hyperparameters (theta, K per channel; theta_free) are chosen by grid
# search: fit on the first 88 weeks, score both stages on the last 16.
# =============================================================================

source("R/00_functions.R")
df <- read.csv("data/weekly_tv_platform.csv")
df$date <- as.Date(df$date)
df$launch_effect <- adstock(df$content_launch, 0.5)   # premiere buzz fades over weeks

train <- df$week <= 88
test  <- !train

# ---- Candidate values ------------------------------------------------------------
cand <- list(
  search  = list(theta = c(0, 0.1, 0.2, 0.3), K = c(30000, 60000, 90000, 120000)),
  social  = list(theta = c(0.1, 0.3, 0.5),    K = c(20000, 35000, 50000, 80000)),
  display = list(theta = c(0.3, 0.5, 0.7),    K = c(45000, 90000, 135000, 180000))
)
theta_free_cand <- c(0.4, 0.5, 0.6, 0.7)

grid <- expand.grid(
  theta_search  = cand$search$theta,  K_search  = cand$search$K,
  theta_social  = cand$social$theta,  K_social  = cand$social$K,
  theta_display = cand$display$theta, K_display = cand$display$K,
  theta_free    = theta_free_cand)

# Pre-compute every transformed series once (fast grid search)
feat <- function(ch, theta, K) saturation(adstock(df[[paste0(ch, "_spend")]], theta), K)
key  <- function(ch, theta, K) paste(ch, theta, K)
cache <- list()
for (ch in CHANNELS) for (th in cand[[ch]]$theta) for (K in cand[[ch]]$K)
  cache[[key(ch, th, K)]] <- feat(ch, th, K)
pool_cache <- lapply(setNames(theta_free_cand, theta_free_cand),
                     function(th) adstock(df$free_registrations, th))

media_matrix <- function(p) cbind(
  search_t  = cache[[key("search",  p$theta_search,  p$K_search)]],
  social_t  = cache[[key("social",  p$theta_social,  p$K_social)]],
  display_t = cache[[key("display", p$theta_display, p$K_display)]])

X1_controls <- cbind(intercept = 1, season = df$season, launch_effect = df$launch_effect)
X2_controls <- cbind(X1_controls, black_friday = df$black_friday)

score <- function(p) {
  M  <- media_matrix(p)
  X1 <- cbind(X1_controls, M)
  X2 <- cbind(X2_controls, M, free_pool = pool_cache[[as.character(p$theta_free)]])
  b1 <- .lm.fit(X1[train, ], df$free_registrations[train])$coefficients
  b2 <- .lm.fit(X2[train, ], df$new_subscriptions[train])$coefficients
  # Media and the upgrade path cannot have negative effects,
  # neither in the training fit nor in the final fit on all weeks
  a1 <- .lm.fit(X1, df$free_registrations)$coefficients
  a2 <- .lm.fit(X2, df$new_subscriptions)$coefficients
  if (any(c(b1[4:6], b2[5:8], a1[4:6], a2[5:8]) < 0)) return(c(NA, NA))
  c(mape(df$free_registrations[test], X1[test, ] %*% b1),
    mape(df$new_subscriptions[test],  X2[test, ] %*% b2))
}

cat("Scoring", nrow(grid), "hyperparameter combinations...\n")
sc <- t(sapply(seq_len(nrow(grid)), function(i) score(grid[i, ])))
grid$mape_free <- sc[, 1]
grid$mape_subs <- sc[, 2]
grid$mape_joint <- (grid$mape_free + grid$mape_subs) / 2
grid <- grid[!is.na(grid$mape_joint), ]
grid <- grid[order(grid$mape_joint), ]
best <- grid[1, ]

# Many settings predict almost equally well. Keep every model within 10% of
# the best hold-out error as "plausible" and use them as an uncertainty range.
plausible <- grid[grid$mape_joint <= best$mape_joint * 1.10, ]
cat(nrow(plausible), "of", nrow(grid), "valid models are plausible (within 10% of best)\n")
cat("Best hyperparameters:\n"); print(best, row.names = FALSE)

# ---- Final models on all weeks ------------------------------------------------------
f_free <- free_registrations ~ search_t + social_t + display_t + season + launch_effect
f_subs <- new_subscriptions  ~ search_t + social_t + display_t + free_pool +
                               season + launch_effect + black_friday

d  <- build_data(df, best)
m1 <- lm(f_free, data = d)
m2 <- lm(f_subs, data = d)
print(summary(m1)); print(summary(m2))

# Hold-out predictions with the chosen settings (for the fit chart)
d$fit_free <- fitted(m1); d$fit_subs <- fitted(m2)
d$pred_free <- d$pred_subs <- NA
d$pred_free[test] <- predict(lm(f_free, data = d[train, ]), d[test, ])
d$pred_subs[test] <- predict(lm(f_subs, data = d[train, ]), d[test, ])

# ---- Decomposition ---------------------------------------------------------------
dec <- decompose(d, m1, m2, best$theta_free)

dir.create("output", showWarnings = FALSE)
saveRDS(list(m1 = m1, m2 = m2, best = best, plausible = plausible, data = d, dec = dec,
             f_free = f_free, f_subs = f_subs),
        "output/model.rds")

# ---- Compare with the truth (only possible because the data is simulated) ----------
truth <- readRDS("data/true_params.rds")
b1 <- coef(m1); b2 <- coef(m2)
cat("\nRecovered vs true parameters:\n")
print(data.frame(
  channel   = CHANNELS,
  theta_est = unlist(best[paste0("theta_", CHANNELS)]), theta_true = truth$media$theta,
  K_est     = unlist(best[paste0("K_", CHANNELS)]),     K_true     = truth$media$K,
  bfree_est = round(b1[paste0(CHANNELS, "_t")]),        bfree_true = truth$media$beta_free,
  bsub_est  = round(b2[paste0(CHANNELS, "_t")]),        bsub_true  = truth$media$beta_sub
), row.names = FALSE)
cat(sprintf("Upgrade rate: est %.4f, true %.4f | theta_free: est %.1f, true %.1f\n",
            b2["free_pool"], truth$conv, best$theta_free, truth$theta_free))
