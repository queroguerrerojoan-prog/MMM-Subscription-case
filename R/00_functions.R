# =============================================================================
# 00 - Helper functions
# The two transformations that make an MMM different from a plain regression,
# plus the steady-state response curves used for ROI and budget scenarios.
# =============================================================================

CHANNELS <- c("search", "social", "display")
LABELS   <- c(search = "Paid search", social = "Paid social", display = "Display")

# Adstock (carryover): part of last week's effect carries into this week.
# theta = share that carries over (0 = none, 0.7 = long memory).
adstock <- function(x, theta) {
  out <- numeric(length(x))
  carry <- 0
  for (t in seq_along(x)) {
    carry  <- x[t] + theta * carry
    out[t] <- carry
  }
  out
}

# Saturation (diminishing returns): output between 0 and 1.
# K = spend level at which a channel reaches half of its maximum effect.
saturation <- function(x, K) x / (x + K)

# Steady-state media pressure if we spent `s` EUR every week.
# With constant spend, adstock settles at s / (1 - theta).
pressure <- function(s, theta, K) saturation(s / (1 - theta), K)

# Steady-state weekly response of ONE channel at weekly spend `s`.
#   free  = free registrations driven by the channel
#   subs  = subscriptions driven by the channel, two paths:
#             direct  : people who subscribe straight away
#             upgrade : free users the channel brought in who later pay
#   With constant free inflow F, the "free pool" adstock settles at F / (1 - theta_free).
channel_response <- function(s, theta, K, beta_free, beta_sub, conv, theta_free) {
  p       <- pressure(s, theta, K)
  free    <- beta_free * p
  direct  <- beta_sub * p
  upgrade <- conv * free / (1 - theta_free)
  data.frame(spend = s, free = free, direct = direct, upgrade = upgrade,
             subs = direct + upgrade)
}

# Model data for one hyperparameter set: media pressure per channel + free pool.
# free_pool = adstock of free registrations = recent free users still "warm"
# enough to upgrade.
build_data <- function(df, p) {
  for (ch in CHANNELS) df[[paste0(ch, "_t")]] <- saturation(
    adstock(df[[paste0(ch, "_spend")]], p[[paste0("theta_", ch)]]), p[[paste0("K_", ch)]])
  df$free_pool <- adstock(df$free_registrations, p$theta_free)
  df
}

# Split every week's results by driver.
#   free_<ch>    free registrations caused by the channel (stage 1)
#   direct_<ch>  subscriptions caused directly by the channel (stage 2)
#   upgrade_<ch> subscriptions from free users the channel brought in:
#                its free registrations, carried in the pool, x upgrade rate
decompose <- function(d, m1, m2, theta_free) {
  b1 <- coef(m1); b2 <- coef(m2); conv <- b2[["free_pool"]]
  out <- data.frame(date = d$date)
  for (ch in CHANNELS) {
    x <- d[[paste0(ch, "_t")]]
    out[[paste0("free_", ch)]]    <- b1[[paste0(ch, "_t")]] * x
    out[[paste0("direct_", ch)]]  <- b2[[paste0(ch, "_t")]] * x
    out[[paste0("upgrade_", ch)]] <- conv * adstock(out[[paste0("free_", ch)]], theta_free)
  }
  # Everything not caused by media: organic, season, premieres, promo
  out$free_base   <- d$free_registrations - rowSums(out[paste0("free_", CHANNELS)])
  out$subs_fitted <- fitted(m2)
  out$subs_base   <- out$subs_fitted -
    rowSums(out[c(paste0("direct_", CHANNELS), paste0("upgrade_", CHANNELS))])
  out
}

mape <- function(actual, predicted) mean(abs(actual - predicted) / actual)
