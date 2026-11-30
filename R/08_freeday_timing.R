# 08_freeday_timing.R — the main within-person model adjusted for free days and sleep timing (reviewer suggestion 3).
# Run after 00b_sleep_extras.R. Same centring of TST as 01_heterogeneity.R, so estimates compare with Tables 2-3.
#   y ~ TST_within + TST_between + free_next + mid_within + mid_between + (1 + TST_within | ID)
# free_next: Friday or Saturday night (next day is a weekend day). Midpoint in hours, split within / between.
source("R/functions.R")
extras <- readRDS("data/derived/daily_extras.rds") %>% select(ID, Study_day, free_next, mid_within, mid_between)

res <- list()
for (lab in names(OUTCOMES)) {
  o <- OUTCOMES[[lab]]; it <- iters(o, "het")
  d <- outcome_data(o) %>% left_join(extras, by = c("ID", "Study_day")) %>% filter(!is.na(mid_within), !is.na(free_next))
  f <- fit_or_load(paste0("timing_", o), formula = y ~ TST_within + TST_between + free_next + mid_within + mid_between + (1 + TST_within | ID),
                   data = d, prior = PRIOR_SLOPE, chains = 4, iter = it[["iter"]], warmup = it[["warmup"]])
  dr <- as_draws_df(f); b <- dr$b_TST_within; s <- dr$sd_ID__TST_within
  ben <- if (o %in% BENEFIT_POSITIVE) pnorm(b / s) else pnorm(-b / s)
  row <- tibble(outcome = lab, days = nrow(d), youths = n_distinct(d$ID),
    pct_benefit = q3(ben)[1], pct_benefit_lo = q3(ben)[2], pct_benefit_hi = q3(ben)[3],
    slope_sd = q3(s)[1], slope_sd_lo = q3(s)[2], slope_sd_hi = q3(s)[3],
    iter = fit_iter(f), max_rhat = max_rhat(f), divergences = n_div(f))
  for (t in c("TST_within", "TST_between", "free_next", "mid_within", "mid_between")) {
    v <- q3(dr[[paste0("b_", t)]]); row[[t]] <- v[1]; row[[paste0(t, "_lo")]] <- v[2]; row[[paste0(t, "_hi")]] <- v[3]
  }
  res[[lab]] <- row
  message("timing done: ", lab)
}
res <- bind_rows(res)
write_csv(res, "output/freeday_timing_full.csv")
cell <- function(t) mapply(function(a, b, c) ci(c(a, b, c)), res[[t]], res[[paste0(t, "_lo")]], res[[paste0(t, "_hi")]])
write_csv(tibble(Outcome = res$outcome, `Days / Youths` = paste(res$days, "/", res$youths),
                 `TST within` = cell("TST_within"), `Slope SD` = cell("slope_sd"),
                 `% beneficial` = sprintf("%.0f%% [%.0f%%, %.0f%%]", 100 * res$pct_benefit, 100 * res$pct_benefit_lo, 100 * res$pct_benefit_hi),
                 `Free day next` = cell("free_next"), `Midpoint within (per h later)` = cell("mid_within"),
                 `Midpoint between (per h later)` = cell("mid_between")),
          "output/table_freeday_timing.csv")
message("08_freeday_timing.R done")
