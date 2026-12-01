# =============================================================================
# 04 - Charts used in the README
# =============================================================================

suppressPackageStartupMessages({ library(ggplot2); library(scales) })
source("R/00_functions.R")
m   <- readRDS("output/model.rds")
r   <- readRDS("output/results.rds")
d   <- m$data
dec <- m$dec

BASE_LABEL <- "Base (organic, season, premieres)"
COL <- c("Paid search" = "#257de0", "Paid social" = "#f47230", "Display" = "#00b894",
         "Base (organic, season, premieres)" = "#c9c7c0")
INK <- "#191919"; INK2 <- "#666666"; GRID <- "#e6e5e0"

theme_case <- theme_minimal(base_size = 12) +
  theme(panel.grid.minor = element_blank(),
        panel.grid.major.x = element_blank(),
        panel.grid.major.y = element_line(colour = GRID, linewidth = 0.3),
        plot.title = element_text(face = "bold", colour = INK),
        plot.subtitle = element_text(colour = INK2),
        axis.text = element_text(colour = INK2),
        axis.title = element_text(colour = INK2),
        strip.text = element_text(face = "bold", colour = INK, size = 11, hjust = 0),
        legend.position = "top", legend.justification = "left",
        legend.title = element_blank(), legend.text = element_text(colour = INK),
        plot.background = element_rect(fill = "white", colour = NA))

dir.create("output/figures", showWarnings = FALSE, recursive = TRUE)
unlink(list.files("output/figures", full.names = TRUE))
save <- function(p, file, h = 4.4) ggsave(file.path("output/figures", file), p,
                                          width = 8.5, height = h, dpi = 150, bg = "white")
eur <- label_dollar(prefix = "€", big.mark = ",")

# ---- 1. Does the model fit? Both stages, incl. unseen weeks ---------------------------
test_start <- min(d$date[!is.na(d$pred_subs)])
fit <- rbind(
  data.frame(date = d$date, kpi = "Free registrations / week", series = "Actual",
             value = d$free_registrations),
  data.frame(date = d$date, kpi = "Free registrations / week", series = "Model",
             value = ifelse(is.na(d$pred_free), d$fit_free, d$pred_free)),
  data.frame(date = d$date, kpi = "New subscriptions / week", series = "Actual",
             value = d$new_subscriptions),
  data.frame(date = d$date, kpi = "New subscriptions / week", series = "Model",
             value = ifelse(is.na(d$pred_subs), d$fit_subs, d$pred_subs)))
p1 <- ggplot(fit, aes(date, value, colour = series, linetype = series)) +
  annotate("rect", xmin = test_start, xmax = max(d$date) + 3, ymin = -Inf, ymax = Inf,
           fill = "#f1f0ec") +
  geom_line(linewidth = 0.6) +
  facet_wrap(~kpi, ncol = 1, scales = "free_y") +
  scale_colour_manual(values = c(Actual = INK, Model = "#257de0")) +
  scale_linetype_manual(values = c(Actual = "solid", Model = "22")) +
  scale_y_continuous(labels = comma) +
  labs(title = "The model tracks both free registrations and subscriptions",
       subtitle = sprintf(paste0("R² %.2f (free) and %.2f (subs) · hold-out error %.1f%% and %.1f%%",
                                 " · shaded = 16 weeks not used to fit"),
                          summary(m$m1)$r.squared, summary(m$m2)$r.squared,
                          100 * m$best$mape_free, 100 * m$best$mape_subs),
       x = NULL, y = NULL) +
  theme_case
save(p1, "01_fit.png", h = 5.6)

# ---- 2. Where did new subscriptions come from? -----------------------------------------
sd <- rbind(
  data.frame(date = d$date, driver = BASE_LABEL, value = dec$subs_base),
  do.call(rbind, lapply(rev(CHANNELS), function(ch) data.frame(
    date = d$date, driver = LABELS[[ch]],
    value = dec[[paste0("direct_", ch)]] + dec[[paste0("upgrade_", ch)]]))))
sd$driver <- factor(sd$driver, levels = c(BASE_LABEL, "Display", "Paid social", "Paid search"))
a <- r$att
p2 <- ggplot(sd, aes(date, value, fill = driver)) +
  geom_area(colour = "white", linewidth = 0.3) +
  scale_fill_manual(values = COL, breaks = names(COL)) +
  scale_y_continuous(labels = comma) +
  labs(title = "About 6 in 10 new subscribers would have come anyway",
       subtitle = sprintf("Share of new subscriptions over 2 years: base %.0f%% · search %.0f%% · social %.0f%% · display %.0f%%",
                          100 * r$base_share_subs, 100 * a["search", "share_subs"],
                          100 * a["social", "share_subs"], 100 * a["display", "share_subs"]),
       x = NULL, y = "New subscriptions / week") +
  theme_case
save(p2, "02_decomposition.png")

# ---- 3. Direct vs via-free-upgrade: the attribution chart ------------------------------
path <- rbind(
  data.frame(channel = a$channel, path = "Subscribed directly", value = a$direct_subs),
  data.frame(channel = a$channel, path = "Registered free, upgraded later", value = a$upgrade_subs))
path$channel <- factor(path$channel, levels = rev(LABELS))
path$path <- factor(path$path, levels = c("Registered free, upgraded later", "Subscribed directly"))
lab <- data.frame(channel = factor(a$channel, levels = rev(LABELS)), total = a$total_subs,
                  txt = sprintf("%s subs · %.0f%% via free tier",
                                comma(round(a$total_subs, -2)), 100 * a$upgrade_pct))
p3 <- ggplot(path, aes(value, channel)) +
  geom_col(aes(fill = path), width = 0.6, colour = "white", linewidth = 0.6) +
  geom_text(data = lab, aes(total, channel, label = txt), hjust = -0.05, size = 3.4,
            colour = INK) +
  scale_fill_manual(values = c("Subscribed directly" = "#257de0",
                               "Registered free, upgraded later" = "#a9c9f2"),
                    breaks = c("Subscribed directly", "Registered free, upgraded later")) +
  scale_x_continuous(labels = comma, expand = expansion(mult = c(0, 0.45))) +
  labs(title = "Social's subscribers arrive through the free tier",
       subtitle = "New subscriptions caused by each channel over 2 years, by path",
       x = "New subscriptions (2 years)", y = NULL) +
  theme_case + theme(panel.grid.major.y = element_blank(),
                     panel.grid.major.x = element_line(colour = GRID, linewidth = 0.3))
save(p3, "03_attribution_paths.png", h = 3.6)

# ---- 4. Response curves (diminishing returns) -------------------------------------------
s <- seq(0, 120000, by = 1000)
rc <- do.call(rbind, lapply(CHANNELS, function(ch) data.frame(
  spend = s, channel = LABELS[[ch]], subs = r$cv_main[[ch]](s)$subs)))
now <- do.call(rbind, lapply(CHANNELS, function(ch) data.frame(
  channel = LABELS[[ch]], spend = r$avg_spend[[ch]],
  subs = r$cv_main[[ch]](r$avg_spend[[ch]])$subs)))
ends <- rc[rc$spend == max(s), ]
p4 <- ggplot(rc, aes(spend, subs, colour = channel)) +
  geom_line(linewidth = 0.9) +
  geom_point(data = now, size = 3, stroke = 1.2, shape = 21, fill = "white") +
  geom_text(data = now, aes(label = paste0("today €", round(spend / 1000), "k")),
            vjust = -1.2, hjust = 0.7, size = 3.2, colour = INK, show.legend = FALSE) +
  geom_text(data = ends, aes(label = channel), hjust = -0.08, size = 3.4, colour = INK,
            show.legend = FALSE) +
  scale_colour_manual(values = COL[1:3], breaks = LABELS) +
  scale_x_continuous(labels = label_dollar(prefix = "€", scale = 1e-3, suffix = "k"),
                     expand = expansion(mult = c(0.02, 0.18))) +
  scale_y_continuous(labels = comma) +
  labs(title = "Search keeps adding subscribers; social and display flatten",
       subtitle = "Weekly subscriptions (direct + upgrades) if this amount were spent every week",
       x = "Weekly spend", y = "Subscriptions / week from channel") +
  theme_case
save(p4, "04_response_curves.png")

# ---- 5. Average vs marginal cost per subscriber ------------------------------------------
u <- r$ranges
cost <- do.call(rbind, lapply(CHANNELS, function(ch) rbind(
  data.frame(channel = LABELS[[ch]], type = "Average cost\n(all subscribers so far)",
             value = a[ch, "cost_per_sub"],
             lo = u[1, paste0("cps_", ch)], hi = u[2, paste0("cps_", ch)]),
  data.frame(channel = LABELS[[ch]], type = "Marginal cost\n(next subscriber)",
             value = r$marg[ch, "marginal_cost_per_sub"],
             lo = u[1, paste0("mcost_", ch)], hi = u[2, paste0("mcost_", ch)]))))
cost$channel <- factor(cost$channel, levels = LABELS)
cap <- 400
cost$hi_c <- pmin(cost$hi, cap)
p5 <- ggplot(cost, aes(channel, value, fill = channel)) +
  geom_col(width = 0.6) +
  geom_errorbar(aes(ymin = lo, ymax = hi_c), width = 0.15, colour = INK2, linewidth = 0.4) +
  geom_text(aes(label = paste0("€", round(value)), y = 18), colour = "white",
            fontface = "bold", size = 3.8) +
  geom_hline(yintercept = r$LTV_SUB, linetype = "22", colour = INK) +
  geom_text(data = data.frame(type = levels(factor(cost$type))[1]), inherit.aes = FALSE,
            aes(x = 0.45, y = r$LTV_SUB + 16), label = paste0("Subscriber LTV €", r$LTV_SUB),
            hjust = 0, size = 3.2, colour = INK) +
  facet_wrap(~type) +
  scale_fill_manual(values = COL, guide = "none") +
  scale_y_continuous(labels = eur, limits = c(0, cap), oob = squish) +
  labs(title = "Search is the cheapest source of subscribers, on average and at the margin",
       subtitle = "Cost per new subscriber (direct + upgrades) · whiskers = middle 90% of plausible models",
       x = NULL, y = NULL) +
  theme_case
save(p5, "05_avg_vs_marginal_cost.png", h = 4.8)

# ---- 6. Budget split: today vs optimal ----------------------------------------------------
sh <- rbind(
  data.frame(scenario = "Today", channel = LABELS,
             share = unlist(r$today_shares[CHANNELS])),
  data.frame(scenario = "Optimal", channel = LABELS,
             share = unlist(r$opt[CHANNELS])))
sh$scenario <- factor(sh$scenario, levels = c("Optimal", "Today"))
sh$channel  <- factor(sh$channel, levels = rev(LABELS))
subs_lab <- data.frame(scenario = factor(c("Today", "Optimal"), levels = c("Optimal", "Today")),
                       txt = sprintf("%s paid subs / week", comma(round(c(r$current, r$opt$weekly_subs)))))
p6 <- ggplot(sh, aes(share, scenario, fill = channel)) +
  geom_col(width = 0.55, colour = "white", linewidth = 0.8) +
  geom_text(aes(label = ifelse(share >= 0.06, paste0(round(100 * share), "%"), "")),
            position = position_stack(vjust = 0.5), colour = "white", fontface = "bold", size = 3.6) +
  geom_text(data = subs_lab, aes(x = 1.02, y = scenario, label = txt), inherit.aes = FALSE,
            hjust = 0, size = 3.4, colour = INK) +
  scale_fill_manual(values = COL[1:3], breaks = LABELS) +
  scale_x_continuous(labels = percent, limits = c(0, 1.4), breaks = seq(0, 1, 0.25)) +
  labs(title = sprintf("Same budget, +%d subscribers a week: shift money towards search",
                       round(r$opt$weekly_subs - r$current)),
       subtitle = sprintf("Total paid budget fixed at €%sk per week · optimal display share in plausible models: %.0f–%.0f%%",
                          round(r$total / 1000), abs(100 * r$ranges[1, "best_display"]),
                          100 * r$ranges[2, "best_display"]),
       x = "Share of weekly budget", y = NULL) +
  theme_case + theme(panel.grid.major.y = element_blank(),
                     panel.grid.major.x = element_line(colour = GRID, linewidth = 0.3))
save(p6, "06_budget_split.png", h = 3.4)

cat("Charts saved to output/figures/\n")
