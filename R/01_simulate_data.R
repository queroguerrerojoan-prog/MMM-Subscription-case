# =============================================================================
# 01 - Simulate 2 years of weekly data for a freemium TV platform (Spain)
# -----------------------------------------------------------------------------
# The platform has two tiers:
#   * Free tier (ad-supported): users register for free and watch with ads
#   * Subscription tier: users pay a monthly fee for the full catalogue, no ads
# People reach the subscription in two ways: they subscribe straight away,
# or they register for free first and upgrade weeks later.
#
# Real company data is confidential, so we SIMULATE data with the same
# patterns. Bonus: because we set the true effects ourselves, we can check
# whether the model recovers them.
# =============================================================================

source("R/00_functions.R")
set.seed(7)

n    <- 104                                        # 2 years of weeks
week <- 1:n
date <- seq(as.Date("2024-01-01"), by = "week", length.out = n)

# ---- Demand drivers (not media) -----------------------------------------------
# Viewing peaks in winter and dips in summer
season <- 1 + 0.20 * cos(2 * pi * (week - 2) / 52)

# Tentpole content premieres (new series seasons, big films, live football)
launch_weeks   <- c(6, 15, 22, 33, 38, 44, 50, 58, 67, 74, 85, 90, 96, 102)
content_launch <- as.integer(week %in% launch_weeks)
launch_effect  <- adstock(content_launch, 0.5)     # buzz fades over a few weeks

# Black Friday: 50% off the first 3 months of subscription
black_friday <- as.integer(week %in% c(48, 100))

# ---- Media spend (EUR per week) -------------------------------------------------
# Paid search: always on, follows demand and spikes when a premiere is searched.
# Weeks 60-67: budget freeze (search cut to 40%) - a useful natural experiment
search  <- round(42000 * season * (1 + 0.25 * content_launch) * runif(n, 0.75, 1.25) *
                 ifelse(week %in% 60:67, 0.4, 1))

# Paid social: 4-week campaigns at high spend, then 4 weeks at a low "always on" level
social  <- round(ifelse(week %% 8 %in% 0:3, runif(n, 45000, 60000), runif(n, 12000, 20000)))

# Display (programmatic + online video): bursts around premieres, low otherwise
display <- round(runif(n, 12000, 22000) + 45000 * adstock(content_launch, 0.3) *
                 runif(n, 0.8, 1.2))

# ---- The "true" world (unknown in real life) ------------------------------------
# Each channel has ONE carryover and saturation shape, but different strengths
# on free registrations (beta_free) and on direct subscriptions (beta_sub).
TRUE_PARAMS <- data.frame(
  channel   = CHANNELS,
  theta     = c(0.1, 0.3, 0.6),          # search acts now; display lingers
  K         = c(60000, 35000, 90000),    # half-saturation (adstocked spend)
  beta_free = c(3500, 6000, 3000),       # max weekly free registrations
  beta_sub  = c(1400, 250, 60)           # max weekly DIRECT subscriptions
)
TRUE_CONV       <- 0.030   # weekly share of the recent free pool that upgrades
TRUE_THETA_FREE <- 0.6     # how long a free user stays "warm" for upgrading

p_media <- sapply(CHANNELS, function(ch) {
  tp <- TRUE_PARAMS[TRUE_PARAMS$channel == ch, ]
  saturation(adstock(get(ch), tp$theta), tp$K)
})

free_registrations <- round(
  7000 * season +                                   # organic: word of mouth, app stores
  3000 * launch_effect +                            # premieres bring people in
  p_media %*% TRUE_PARAMS$beta_free +               # paid media
  rnorm(n, 0, 350))

new_subscriptions <- round(
  700 * season +                                    # organic direct subscribers
  500 * launch_effect +                             # premieres
  350 * black_friday +                              # price promo
  TRUE_CONV * adstock(free_registrations, TRUE_THETA_FREE) +   # free users upgrading
  p_media %*% TRUE_PARAMS$beta_sub +                # paid media, direct
  rnorm(n, 0, 60))

df <- data.frame(date, week, free_registrations, new_subscriptions,
                 search_spend = search, social_spend = social, display_spend = display,
                 season = round(season, 4), content_launch, black_friday)

dir.create("data", showWarnings = FALSE)
write.csv(df, "data/weekly_tv_platform.csv", row.names = FALSE)
saveRDS(list(media = TRUE_PARAMS, conv = TRUE_CONV, theta_free = TRUE_THETA_FREE),
        "data/true_params.rds")

cat("Saved", n, "weeks to data/weekly_tv_platform.csv\n")
