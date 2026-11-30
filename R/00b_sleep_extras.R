# 00b_sleep_extras.R — night-level variables for the sleep-regulation and timing analyses (07, 08).
# Run after 00_clean_data.R. Reads the raw sleep file for weekday, bedtime, sleep-onset latency and WASO.
# Writes data/derived/daily_extras.rds (git-ignored) and output/00b_sleep_extras_log.txt.
#
# Each row is a night; the morning affect report is the following morning.
#   TST_base      youth's mean TST over baseline nights (study days 1-7), i.e. habitual sleep before the manipulation
#   TST_dev       tonight's TST minus TST_base (hours longer than habitual)
#   prior2_dev    mean of the two previous nights' TST minus TST_base (both nights observed, consecutive study days)
#   roll3_dev     mean of tonight and the two previous nights minus TST_base
#   TST_base_c    TST_base, grand-mean centred over day rows (between-person habitual sleep)
#   free_next     1 if the night is a Friday or Saturday night (the next day is a weekend day)
#   midpoint      estimated sleep midpoint, hours after noon (e.g. 15 = 3:00 a.m.):
#                 onset = bedtime + sleep-onset latency; offset = onset + TST + WASO; midpoint = (onset + offset) / 2
#   mid_within / mid_between   midpoint split like TST (person-mean centred / grand-mean centred over day rows)
invisible(Sys.setlocale("LC_CTYPE", "C.UTF-8"))
suppressPackageStartupMessages({ library(dplyr); library(readr); library(haven) })
DATA_DIR <- Sys.getenv("DATA_DIR", "data/raw")
daily <- readRDS("data/derived/daily.rds")

wdays <- c("Monday", "Tuesday", "Wednesday", "Thursday", "Friday", "Saturday", "Sunday")
# Bedtime is stored as "11:06PM", "12:06AM" or as an Excel day fraction ("0.90277777"); return hours after noon,
# or NA for a bedtime outside 6 p.m.-6 a.m.
bed_hours <- function(b) {
  b <- trimws(as.character(b)); out <- rep(NA_real_, length(b))
  ampm <- grepl("^[0-9]{1,2}:[0-9]{2}\\s*[AP]M$", b, ignore.case = TRUE)
  hh <- as.numeric(sub(":.*", "", b[ampm])); mm <- as.numeric(sub("^[0-9]+:([0-9]{2}).*", "\\1", b[ampm]))
  pm <- grepl("PM", b[ampm], ignore.case = TRUE)
  h24 <- (hh %% 12) + ifelse(pm, 12, 0) + mm / 60
  out[ampm] <- h24
  frac <- !ampm & grepl("^[0-9.]+$", b)
  v <- as.numeric(b[frac]); v <- ifelse(v >= 1, v / 100, v)   # values >= 1 lost their leading "0.0" (2.15277 = 0.0215277 day = 00:31)
  out[frac] <- v * 24
  h <- ifelse(out < 12, out + 24, out) - 12                     # hours after noon
  ifelse(!is.na(h) & h >= 6 & h <= 18, h, NA_real_)             # 6 p.m. to 6 a.m.; others are AM/PM entry errors -> missing
}

raw <- read_sav(file.path(DATA_DIR, "THSS Daily Sleep and Diary Data.sav")) %>%
  mutate(ID = as.numeric(id), Study_day = as.numeric(Study_Day),
         # in some rows the weekday and the date are in swapped columns
         weekday = ifelse(as.character(Day) %in% wdays, as.character(Day), ifelse(as.character(Date) %in% wdays, as.character(Date), NA)),
         bed = bed_hours(Bedtime_d), SOL = as.numeric(SOL_d), WASO = pmax(as.numeric(WASO_d), 0)) %>%
  select(ID, Study_day, weekday, bed, SOL, WASO, School_d)

x <- daily %>% select(ID, Study_day, TST_hours) %>% left_join(raw, by = c("ID", "Study_day")) %>%
  arrange(ID, Study_day) %>% group_by(ID) %>%
  mutate(TST_base = mean(TST_hours[Study_day <= 7], na.rm = TRUE),
         n_base = sum(!is.na(TST_hours[Study_day <= 7])),
         TST_dev = TST_hours - TST_base,
         l1 = ifelse(lag(Study_day, 1) == Study_day - 1, lag(TST_hours, 1), NA),
         l2 = ifelse(lag(Study_day, 2) == Study_day - 2, lag(TST_hours, 2), NA),
         prior2_dev = (l1 + l2) / 2 - TST_base,
         roll3_dev = (TST_hours + l1 + l2) / 3 - TST_base,
         midpoint = ifelse(is.na(TST_hours), NA, bed + SOL / 60 + (TST_hours + WASO / 60) / 2),
         mid_pm = mean(midpoint, na.rm = TRUE), mid_within = midpoint - mid_pm) %>%
  ungroup() %>%
  mutate(TST_base_c = TST_base - mean(TST_base[!is.na(TST_hours)], na.rm = TRUE),
         mid_between = mid_pm - mean(mid_pm[!is.na(midpoint)], na.rm = TRUE),
         free_next = as.numeric(weekday %in% c("Friday", "Saturday")),
         day_c = (Study_day - 11) / 7) %>%
  select(ID, Study_day, TST_hours, weekday, free_next, School_d, TST_base, n_base, TST_base_c, TST_dev, prior2_dev, roll3_dev,
         bed, SOL, WASO, midpoint, mid_within, mid_between, day_c)

saveRDS(x, "data/derived/daily_extras.rds")
nt <- x %>% filter(!is.na(TST_dev))
log <- c(sprintf("Nights with TST: %d; with weekday: %d; with midpoint: %d (bedtime outside 6 p.m.-6 a.m. set missing); with prior-2-night average: %d",
                 nrow(nt), sum(!is.na(nt$weekday)), sum(!is.na(nt$midpoint)), sum(!is.na(nt$prior2_dev))),
         sprintf("Baseline nights per youth: min %d, median %.0f", min(x$n_base[!duplicated(x$ID)]), median(x$n_base[!duplicated(x$ID)])),
         sprintf("Free-day nights (Fri/Sat): %d of %d", sum(nt$free_next == 1, na.rm = TRUE), sum(!is.na(nt$weekday))),
         sprintf("TST on free-day vs other nights: %.2f vs %.2f h", mean(nt$TST_hours[nt$free_next == 1]), mean(nt$TST_hours[nt$free_next == 0])),
         sprintf("Midpoint (hours after noon): mean %.2f (%.2f), range %.2f to %.2f; free-day vs other: %.2f vs %.2f",
                 mean(nt$midpoint, na.rm = TRUE), sd(nt$midpoint, na.rm = TRUE), min(nt$midpoint, na.rm = TRUE), max(nt$midpoint, na.rm = TRUE),
                 mean(nt$midpoint[nt$free_next == 1], na.rm = TRUE), mean(nt$midpoint[nt$free_next == 0], na.rm = TRUE)),
         sprintf("Correlation of tonight's deviation with prior-2-night deviation: r = %.2f",
                 cor(nt$TST_dev, nt$prior2_dev, use = "complete.obs")))
writeLines(log, "output/00b_sleep_extras_log.txt"); message(paste(log, collapse = "\n"))
