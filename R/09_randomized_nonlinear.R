# 09_randomized_nonlinear.R — two sensitivity analyses suggested by A. Mousavi-Raad.
#   (a) Randomized youths only: the main random-slope model refit without the 12 youths who completed only the
#       baseline week (they slept longer and contributed fewer days).
#   (b) Nonlinearity: adds a quadratic within-person TST term to the main model, to check whether the
#       within-person association bends (e.g. benefits that level off or reverse at longer sleep).
source("R/functions.R")
randomized <- person %>% filter(analytic, Group %in% c(0, 1)) %>% pull(ID)

res <- list()
for (lab in names(OUTCOMES)) {
  o <- OUTCOMES[[lab]]; it <- iters(o, "het")
  d <- outcome_data(o)
  dr <- d %>% filter(ID %in% randomized)
  fr <- fit_or_load(paste0("rand_only_", o), formula = y ~ TST_within + TST_between + (1 + TST_within | ID),
                    data = dr, prior = PRIOR_SLOPE, chains = 4, iter = it[["iter"]], warmup = it[["warmup"]])
  dq <- d %>% mutate(TST_within2 = TST_within^2)
  fq <- fit_or_load(paste0("quad_", o), formula = y ~ TST_within + TST_within2 + TST_between + (1 + TST_within | ID),
                    data = dq, prior = PRIOR_SLOPE, chains = 4, iter = it[["iter"]], warmup = it[["warmup"]])
  a <- as_draws_df(fr); b <- a$b_TST_within; s <- a$sd_ID__TST_within
  ben <- if (o %in% BENEFIT_POSITIVE) pnorm(b / s) else pnorm(-b / s)
  q <- as_draws_df(fq)
  qb <- q3(b); qs <- q3(s); qp <- q3(ben); ql <- q3(q$b_TST_within); qq <- q3(q$b_TST_within2)
  res[[lab]] <- tibble(outcome = lab,
    rand_days = nrow(dr), rand_youths = n_distinct(dr$ID),
    rand_b = qb[1], rand_b_lo = qb[2], rand_b_hi = qb[3],
    rand_sd = qs[1], rand_sd_lo = qs[2], rand_sd_hi = qs[3],
    rand_pct = qp[1], rand_pct_lo = qp[2], rand_pct_hi = qp[3],
    quad_days = nrow(dq), lin_b = ql[1], lin_b_lo = ql[2], lin_b_hi = ql[3],
    quad_b = qq[1], quad_b_lo = qq[2], quad_b_hi = qq[3],
    max_rhat = max(max_rhat(fr), max_rhat(fq)), divergences = n_div(fr) + n_div(fq))
  message("09 done: ", lab)
}
res <- bind_rows(res)
write_csv(res, "output/randomized_nonlinear_full.csv")
cell <- function(a, b, c) mapply(function(x, y, z) ci(c(x, y, z)), a, b, c)
write_csv(tibble(Outcome = res$outcome, `Randomized only: days / youths` = paste(res$rand_days, "/", res$rand_youths),
                 `Within-person TST` = cell(res$rand_b, res$rand_b_lo, res$rand_b_hi),
                 `Slope SD` = cell(res$rand_sd, res$rand_sd_lo, res$rand_sd_hi),
                 `% beneficial` = sprintf("%.0f%% [%.0f%%, %.0f%%]", 100 * res$rand_pct, 100 * res$rand_pct_lo, 100 * res$rand_pct_hi),
                 `Quadratic model: linear` = cell(res$lin_b, res$lin_b_lo, res$lin_b_hi),
                 `Quadratic term` = cell(res$quad_b, res$quad_b_lo, res$quad_b_hi)),
          "output/table_randomized_nonlinear.csv")
message("09_randomized_nonlinear.R done")
