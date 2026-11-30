# 07_sleep_regulation.R — single-night vs sustained longer sleep (reviewer suggestions 1-2).
# Run after 00b_sleep_extras.R. Sleep is centred on each youth's baseline-week (days 1-7) mean, so "longer than
# usual" means longer than habitual sleep before the manipulation; for extension youths it includes the extension
# rather than removing it. A linear study-day term absorbs general time trends (anchored by habitual-sleep youths),
# and free_next (Friday/Saturday night) keeps weekend nights, which are longer and followed by better mornings,
# from standing in for sleep (an unadjusted check found prior-night sleep confounded with weekends).
#   A  single night:          y ~ TST_dev + TST_base_c + day_c + free_next + (1 + TST_dev | ID)                       all nights
#   B  sustained (3 nights):  y ~ roll3_dev + TST_base_c + day_c + free_next + (1 + roll3_dev | ID)                   nights with 2 prior nights
#   C  acute vs cumulative:   y ~ TST_dev + prior2_dev + TST_base_c + day_c + free_next + (1 + TST_dev + prior2_dev | ID)   same nights as B
source("R/functions.R")
extras <- readRDS("data/derived/daily_extras.rds") %>% select(ID, Study_day, TST_base_c, TST_dev, prior2_dev, roll3_dev, day_c, free_next)

summ <- function(f, d, lab, o, model, terms) {
  dr <- as_draws_df(f)
  bind_rows(lapply(terms, function(t) {
    bd <- dr[[paste0("b_", t)]]; sd_ <- dr[[paste0("sd_ID__", t)]]
    ben <- if (o %in% BENEFIT_POSITIVE) pnorm(bd / sd_) else pnorm(-bd / sd_)
    qb <- q3(bd); qs <- q3(sd_); qp <- q3(ben)
    tibble(outcome = lab, model = model, term = t, days = nrow(d), youths = n_distinct(d$ID),
           b = qb[1], b_lo = qb[2], b_hi = qb[3],
           slope_sd = qs[1], slope_sd_lo = qs[2], slope_sd_hi = qs[3],
           pct_benefit = qp[1], pct_benefit_lo = qp[2], pct_benefit_hi = qp[3],
           iter = fit_iter(f), max_rhat = max_rhat(f), divergences = n_div(f))
  }))
}

res <- list()
for (lab in names(OUTCOMES)) {
  o <- OUTCOMES[[lab]]; it <- iters(o, "het")
  d <- outcome_data(o) %>% select(-any_of("day_c")) %>% left_join(extras, by = c("ID", "Study_day")) %>% filter(!is.na(TST_dev))
  d3 <- d %>% filter(!is.na(prior2_dev))
  fa <- fit_or_load(paste0("reg_single_", o), formula = y ~ TST_dev + TST_base_c + day_c + free_next + (1 + TST_dev | ID),
                    data = d, prior = PRIOR_SLOPE, chains = 4, iter = it[["iter"]], warmup = it[["warmup"]])
  fb <- fit_or_load(paste0("reg_roll3_", o), formula = y ~ roll3_dev + TST_base_c + day_c + free_next + (1 + roll3_dev | ID),
                    data = d3, prior = PRIOR_SLOPE, chains = 4, iter = it[["iter"]], warmup = it[["warmup"]])
  fc <- fit_or_load(paste0("reg_acute_cum_", o), formula = y ~ TST_dev + prior2_dev + TST_base_c + day_c + free_next + (1 + TST_dev + prior2_dev | ID),
                    data = d3, prior = PRIOR_SLOPE, chains = 4, iter = it[["iter"]], warmup = it[["warmup"]])
  res[[lab]] <- bind_rows(summ(fa, d, lab, o, "A single night", "TST_dev"),
                          summ(fb, d3, lab, o, "B 3-night average", "roll3_dev"),
                          summ(fc, d3, lab, o, "C acute + prior 2 nights", c("TST_dev", "prior2_dev"))) %>%
    mutate(free_next = c(q3(as_draws_df(fa)$b_free_next)[1], q3(as_draws_df(fb)$b_free_next)[1], rep(q3(as_draws_df(fc)$b_free_next)[1], 2)))
  message("sleep regulation done: ", lab)
}
res <- bind_rows(res)
write_csv(res, "output/sleep_regulation_full.csv")
write_csv(res %>% transmute(Outcome = outcome, Model = model,
    Predictor = recode(term, TST_dev = "Tonight vs habitual", roll3_dev = "3-night average vs habitual", prior2_dev = "Prior 2 nights vs habitual"),
    `Days / Youths` = paste(days, "/", youths),
    `b [95% CrI]` = mapply(function(a, b, c) ci(c(a, b, c)), b, b_lo, b_hi),
    `Slope SD [95% CrI]` = mapply(function(a, b, c) ci(c(a, b, c)), slope_sd, slope_sd_lo, slope_sd_hi),
    `% beneficial` = sprintf("%.0f%% [%.0f%%, %.0f%%]", 100 * pct_benefit, 100 * pct_benefit_lo, 100 * pct_benefit_hi)),
  "output/table_sleep_regulation.csv")
message("07_sleep_regulation.R done")
