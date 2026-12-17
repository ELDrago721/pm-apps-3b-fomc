## Assignment 3B - The FOMC cycle: Tasks 1-7 (merged group script)
## Runs top to bottom from the folder that holds data.RData. Packages: xts, sandwich, lmtest.
## Tasks 1-4: plots as png in the working directory. Tasks 5-7: out_5_7/tables (csv) and out_5_7/figures (png).
library(xts)
load("data.RData")

## ---- section 1: Data analysis ---------------------------------------
# Data check requested by the sheet: sample period, frequency, number of
# observations, missing values and their treatment, summary statistics
# (mean, volatility, min, max, skewness), time series plot, histogram.
# Plots are written next to the script so the slides can pick them up.

skew <- function(x) mean((x - mean(x))^3) / sd(x)^3

describe <- function(x, name) {
  x <- x[!is.na(x)]
  data.frame(variable = name, n = length(x), mean = mean(x), sd = sd(x),
             min = min(x), max = max(x), skew = skew(x))
}

cat("== Fama/French daily factors (ff_daily) ==\n")
cat("period:", format(min(ff_daily$date)), "to", format(max(ff_daily$date)),
    "| obs:", nrow(ff_daily), "| frequency: daily trading days | NAs:", sum(is.na(ff_daily)), "\n")
print(rbind(describe(ff_daily$Mkt_RF, "Mkt-RF (%)"), describe(ff_daily$RF, "RF (%)")), digits = 4, row.names = FALSE)
cat("most extreme Mkt-RF days:\n")
o <- order(abs(ff_daily$Mkt_RF), decreasing = TRUE)[1:5]
print(data.frame(date = ff_daily$date[o], Mkt_RF = ff_daily$Mkt_RF[o]), row.names = FALSE)

cat("\n== FRED DGS2 / DGS10 (fred) ==\n")
cat("period:", format(min(index(fred))), "to", format(max(index(fred))),
    "| obs:", nrow(fred), "| frequency: every business day\n")
cat("NAs:", sum(is.na(fred$DGS2)), "of", nrow(fred), "(DGS2 and DGS10 have identical NA dates)\n")
cat("treatment: last observation carried forward onto the stock-trading calendar\n")
print(rbind(describe(fred$DGS2, "DGS2 (%)"), describe(fred$DGS10, "DGS10 (%)")), digits = 4, row.names = FALSE)
cat("NA dates are Treasury-market holidays (MLK Day etc.) when stocks still trade;\n")
cat("first NA dates:", paste(format(index(fred)[which(is.na(fred$DGS2))][1:5])), "\n")

cat("\n== meeting calendars ==\n")
cat("fomc:", nrow(fomc), "scheduled meetings,", format(min(fomc$meetingdate)), "to", format(max(fomc$meetingdate)), "\n")
cat("board:", nrow(board), "discount-rate meetings,", format(min(board$date)), "to", format(max(board$date)), "\n")
cat("board_all:", nrow(board_all), "all Board meeting days,", format(min(board_all$date)), "to", format(max(board_all$date)), "\n")

cat("\nunusual: Mkt-RF outliers are the usual crisis days (2008-10, 2020-03); the RF series\n")
cat("switches source in 2024-06 (Ibbotson -> ICE BofA 1-month T-bill index, per Ken French).\n")

# time series plot and histogram (2x2: Mkt-RF, RF, DGS2, DGS10)
png("data_check_ts.png", width = 1000, height = 750)
par(mfrow = c(2, 2))
plot(ff_daily$date, ff_daily$Mkt_RF, type = "l", main = "Mkt-RF (%)", xlab = "", ylab = "")
plot(ff_daily$date, ff_daily$RF, type = "l", main = "RF (%)", xlab = "", ylab = "")
plot(index(fred), fred$DGS2, type = "l", main = "DGS2 (%)", xlab = "", ylab = "")
plot(index(fred), fred$DGS10, type = "l", main = "DGS10 (%)", xlab = "", ylab = "")
dev.off()
png("data_check_hist.png", width = 1000, height = 750)
par(mfrow = c(2, 2))
hist(ff_daily$Mkt_RF, breaks = 100, main = "Mkt-RF (%)")
hist(ff_daily$RF, breaks = 60, main = "RF (%)")
hist(na.omit(fred$DGS2), breaks = 60, main = "DGS2 (%)")
hist(na.omit(fred$DGS10), breaks = 60, main = "DGS10 (%)")
dev.off()
cat("\nwrote data_check_ts.png and data_check_hist.png\n")

## ---- section 2: FOMC cycle time ---------------------------------------
cal_end  <- max(ff_daily$date)
meet     <- sort(unique(fomc$meetingdate))
all_days <- seq(min(meet), cal_end, by = "day")
weekdays <- all_days[!weekdays(all_days) %in% c("Saturday", "Sunday")]

# daily excess return (%) on the weekday calendar, 0 on holidays
ret <- rep(0, length(weekdays))
names(ret) <- as.character(weekdays)
common <- intersect(names(ret), as.character(ff_daily$date))
ret[common] <- ff_daily$Mkt_RF[match(common, as.character(ff_daily$date))]

# just a section that labels the days in accordance with section 2 of the assignment
# labels days from 0 to N where 0 is the day of the meeting
# label the 6 days before the next meeting -6 to -1
# pattern should be: 0, 1, 2, 3, 4, 5, 6, 7, -6, -5, -4, -3, -2, -1, 0
# NOTE - 7 here is an arbitrary number, in actuality probably larger N
day <- rep(NA_integer_, length(weekdays))
cycle <- rep(NA_integer_, length(weekdays))  # cycle number k (used for clustering in task 4)
for (k in seq_along(meet)) {
  announcement <- meet[k]
  next_meeting <- if (k < length(meet)) meet[k + 1] else cal_end + 10
  in_interval  <- which(weekdays >= announcement & weekdays < next_meeting)

  gap      <- length(in_interval) - 1L
  position <- seq_along(in_interval) - 1L

  cycle_day <- ifelse(position == 0, 0,
                      ifelse(position <= gap - 6, position,
                             position - gap - 1))
  day[in_interval] <- cycle_day
  cycle[in_interval] <- k
}
day_all <- day   # copy that keeps days > 33 (used in task 7 to count meetings there as "dropped")
day[day > 33] <- NA_real_  # days beyond day 33 are dropped

# week in cycle time: week -1 = days -6 to -2, week 0 = days -1 to 3,
# week k>=1 = days 5k-1 to 5k+3 (week 6 = days 29 to 33)
# week 0 is the week of the announcement, week -1 is one week before it
# positive weeks are after the announcement
week <- ifelse(is.na(day), NA_real_,
               ifelse(day >= 4, (day + 1) %/% 5, ifelse(day >= -1, 0, -1)))

## ---- Task 1: five-day cumulative excess return from day t to t+4 ----
n    <- length(weekdays)
cum5 <- rep(NA_real_, n)
for (i in 1:(n - 4)) {
  cum5[i] <- sum(ret[i:(i + 4)])   # five-day cumulative excess return from day i to day i+4
}

## average by cycle day, sample 1994-2016
in_sample <- weekdays >= as.Date("1994-01-01") & weekdays <= as.Date("2016-12-31") & !is.na(day)
avg_day <- aggregate(cum5[in_sample] ~ day[in_sample], FUN = mean)
names(avg_day) <- c("day", "avg_cum5")
avg_day$week <- ifelse(avg_day$day >= 4, (avg_day$day + 1) %/% 5,
                       ifelse(avg_day$day >= -1, 0, -1))

# average 5-day cumulative excess return (%) by FOMC cycle day
print(avg_day, digits = 4)

## plot (compare with Figure 1 of Cieslak, Morse, Vissing-Jorgensen 2019)
png("task1_cycle_plot.png", width = 900, height = 550)
plot(avg_day$day, avg_day$avg_cum5, type = "b", pch = 16, cex = 0.7,
     xlim = c(-6, 33), xlab = "Day in FOMC cycle", ylab = "Avg. 5-day cumulative excess return (%)",
     main = "Average 5-day cumulative excess return by day in FOMC cycle, 1994-2016")
abline(v = c(-6, -1, 4, 9, 14, 19, 24, 29), lty = 3, col = "grey")
abline(h = 0, lty = 2)
legend("topleft", legend = c("even weeks 0,2,4,6", "odd weeks -1,1,3,5"),
       col = c("red", "blue"), pch = 16, lty = 1)
points(avg_day$day[avg_day$week %in% c(0, 2, 4, 6)],
       avg_day$avg_cum5[avg_day$week %in% c(0, 2, 4, 6)], col = "red", pch = 16)
points(avg_day$day[avg_day$week %in% c(-1, 1, 3, 5)],
       avg_day$avg_cum5[avg_day$week %in% c(-1, 1, 3, 5)], col = "blue", pch = 16)
dev.off()

# The two plots look really similar
# The results seem to line up with the paper


## ---- Task 2: regress daily excess return on week dummies ---------------
# dummy for week 0, dummy for weeks 2, 4, 6 (even weeks except week 0)
W0   <- !is.na(week) & week == 0
W246 <- !is.na(week) & week %in% c(2, 4, 6)

library(sandwich)
library(lmtest)

# regression with heteroskedasticity-robust (HC1) t-statistics
reg <- function(from, to) {
  s <- !is.na(week) & weekdays >= as.Date(from) & weekdays <= as.Date(to)
  fit <- lm(ret[s] ~ W0[s] + W246[s])
  ct  <- coeftest(fit, vcov = vcovHC(fit, type = "HC1"))
  c(N = sum(s),
    const = ct[1, 1], const_t = ct[1, 3],
    W0 = ct[2, 1],    W0_t = ct[2, 3],
    W246 = ct[3, 1],  W246_t = ct[3, 3])
}

ours <- rbind(
  "1994-2016" = reg("1994-01-01", "2016-12-31"),
  "1994-2013" = reg("1994-01-01", "2013-12-31"),
  "2014-2016" = reg("2014-01-01", "2016-12-31"))
ours

# paper's Table I, Panels A and B (coefficient, robust t)
paper <- rbind(
  "1994-2013" = c(N = 5214, const = -0.021, const_t = -0.96, W0 = 0.136, W0_t = 2.76, W246 = 0.099, W246_t = 2.65),
  "2014-2016" = c(N =  783, const = -0.049, const_t = -1.15, W0 = 0.174, W0_t = 1.92, W246 = 0.176, W246_t = 2.67))

print(cbind(ours[2:3,], paper), digits = 4)

# once again, results almost identical

## ---- Task 3: trading strategies -----------------------------------------
# hold stocks on all days, in even weeks only, in odd weeks only;
# on the other days the investor earns no return
s    <- !is.na(week) & weekdays >= as.Date("1994-01-01") & weekdays <= as.Date("2016-12-31")
even <- week %in% c(0, 2, 4, 6)
odd  <- week %in% c(-1, 1, 3, 5)

# risk-free rate on the same weekday calendar (0 on holidays)
rf <- rep(0, length(weekdays)); names(rf) <- as.character(weekdays)
rf[common] <- ff_daily$RF[match(common, as.character(ff_daily$date))]
gross <- ret + rf   # gross stock market return (%)

daily <- data.frame(year = format(weekdays[s], "%Y"),
                    all  = ret[s],
                    even = ifelse(even[s], ret[s], 0),
                    odd  = ifelse(odd[s],  ret[s], 0))
ann <- aggregate(. ~ year, daily, sum)   # annual excess return (%)

ours3 <- data.frame(
  strategy    = c("all days", "even weeks only", "odd weeks only"),
  mean_annual = c(mean(ann$all), mean(ann$even), mean(ann$odd)),
  sd_annual   = c(sd(ann$all),   sd(ann$even),   sd(ann$odd)))
ours3$sharpe <- ours3$mean_annual / ours3$sd_annual
# value of $1 at start of 1994: compound the gross return on held days only
ours3$dollar <- c(prod(1 + gross[s]/100),
                   prod(1 + ifelse(even[s], gross[s], 0)/100),
                   prod(1 + ifelse(odd[s],  gross[s], 0)/100))
print(ours3, digits = 4, row.names = FALSE)

# paper's Table I, Panel C
paper3 <- data.frame(
  strategy    = c("all days", "even weeks only", "odd weeks only"),
  mean_annual = c(8.48, 12.15, -3.13),
  sd_annual   = c(18.71, 13.15, 14.23),
  sharpe      = c(0.45, 0.92, -0.22),
  dollar      = c(7.68, 15.22, 0.51))
print(cbind(ours3, paper3[, -1]), digits = 4, row.names = FALSE)

# and again, very similar results

## ---- Task 4: extension to 09/2026 and subsamples -------------------------
# the same code as in tasks 1-3, run once per sample; the task 2 regression
# additionally reports t-stats clustered by five-day period: each individual
# five-day period (cycle number x cycle week) is its own cluster, so there are
# roughly 8 clusters per FOMC cycle instead of just 8 clusters in total
# days -6 to -1 belong to the upcoming meeting's cycle (so week 0 = days -1 to 3
# is one period and is not split across two cycle numbers)
cycle_id  <- ifelse(!is.na(day) & day < 0, cycle + 1L, cycle)
period_id <- ifelse(is.na(week), NA, paste(cycle_id, week, sep = "_"))
samples <- list("1994-2026" = c("1994-01-01", "2026-09-30"),
                "1994-2003" = c("1994-01-01", "2003-12-31"),
                "2004-2016" = c("2004-01-01", "2016-12-31"),
                "2017-2026" = c("2017-01-01", "2026-09-30"))

for (nm in names(samples)) {
  s <- !is.na(week) & weekdays >= as.Date(samples[[nm]][1]) & weekdays <= as.Date(samples[[nm]][2])
  cat("\n=====", nm, " N =", sum(s), "=====\n")

  # task 1 code: average 5-day cumulative excess return by cycle day
  avg_day <- aggregate(cum5[s] ~ day[s], FUN = mean)
  names(avg_day) <- c("day", "avg_cum5")
  avg_day$week <- ifelse(avg_day$day >= 4, (avg_day$day + 1) %/% 5,
                         ifelse(avg_day$day >= -1, 0, -1))
  cat("by cycle week:\n")
  print(aggregate(avg_cum5 ~ week, avg_day, mean), digits = 3, row.names = FALSE)

  # Figure 1-style plot for this sample (same layout as the task 1 plot)
  png(paste0("task4_cycle_plot_", nm, ".png"), width = 900, height = 550)
  plot(avg_day$day, avg_day$avg_cum5, type = "b", pch = 16, cex = 0.7,
       xlim = c(-6, 33), xlab = "Day in FOMC cycle", ylab = "Avg. 5-day cumulative excess return (%)",
       main = paste("Average 5-day cumulative excess return by day in FOMC cycle,", nm))
  abline(v = c(-6, -1, 4, 9, 14, 19, 24, 29), lty = 3, col = "grey")
  abline(h = 0, lty = 2)
  legend("topleft", legend = c("even weeks 0,2,4,6", "odd weeks -1,1,3,5"),
         col = c("red", "blue"), pch = 16, lty = 1)
  points(avg_day$day[avg_day$week %in% c(0, 2, 4, 6)],
         avg_day$avg_cum5[avg_day$week %in% c(0, 2, 4, 6)], col = "red", pch = 16)
  points(avg_day$day[avg_day$week %in% c(-1, 1, 3, 5)],
         avg_day$avg_cum5[avg_day$week %in% c(-1, 1, 3, 5)], col = "blue", pch = 16)
  dev.off()

  # task 2 code: same reg() as above, plus t-stats clustered by five-day period
  print(reg(samples[[nm]][1], samples[[nm]][2]), digits = 3)
  fit   <- lm(ret[s] ~ W0[s] + W246[s])
  ct_cl <- coeftest(fit, vcov = vcovCL(fit, cluster = period_id[s], type = "HC1"))
  cat("clustered t (", length(unique(period_id[s])), "five-day clusters ): W0 =",
      ct_cl[2, 3], " W246 =", ct_cl[3, 3], "\n")

  # task 3 code: same strategy block as above
  even <- week %in% c(0, 2, 4, 6)
  odd  <- week %in% c(-1, 1, 3, 5)
  daily <- data.frame(year = format(weekdays[s], "%Y"),
                      all  = ret[s],
                      even = ifelse(even[s], ret[s], 0),
                      odd  = ifelse(odd[s],  ret[s], 0))
  ann <- aggregate(. ~ year, daily, sum)
  ours3 <- data.frame(
    strategy    = c("all days", "even weeks only", "odd weeks only"),
    mean_annual = c(mean(ann$all), mean(ann$even), mean(ann$odd)),
    sd_annual   = c(sd(ann$all),   sd(ann$even),   sd(ann$odd)))
  ours3$sharpe <- ours3$mean_annual / ours3$sd_annual
  ours3$dollar <- c(prod(1 + gross[s]/100),
                     prod(1 + ifelse(even[s], gross[s], 0)/100),
                     prod(1 + ifelse(odd[s],  gross[s], 0)/100))
  print(ours3, digits = 3, row.names = FALSE)
}

# the pattern is just completely gone past 2016


#############################################################################
## ---- Setup for tasks 5-7 (uses the cycle-time objects from section 2) -----
dir.create("out_5_7/tables",  recursive = TRUE, showWarnings = FALSE)
dir.create("out_5_7/figures", recursive = TRUE, showWarnings = FALSE)
E <- W0 | W246   # even week (weeks 0, 2, 4, 6); W0, W246, period_id come from tasks 2 and 4

# samples for tasks 5 and 6: the paper's sample plus the task 4 samples
samples <- list("1994-2016" = c("1994-01-01", "2016-12-31"),
                "1994-2026" = c("1994-01-01", "2026-09-30"),
                "1994-2003" = c("1994-01-01", "2003-12-31"),
                "2004-2016" = c("2004-01-01", "2016-12-31"),
                "2017-2026" = c("2017-01-01", "2026-09-30"))
in_s <- function(nm) !is.na(week) & weekdays >= as.Date(samples[[nm]][1]) & weekdays <= as.Date(samples[[nm]][2])

# regression of y on W0 and W246 (as in task 2): coefficients, HC1 t and t clustered by five-day period (task 4)
reg2 <- function(y, s) {
  fit <- lm(y[s] ~ W0[s] + W246[s])
  hc  <- coeftest(fit, vcov = vcovHC(fit, type = "HC1"))
  cl  <- coeftest(fit, vcov = vcovCL(fit, cluster = period_id[s], type = "HC1"))
  c(N = sum(s), const = hc[1, 1], const_t = hc[1, 3],
    W0 = hc[2, 1], W0_t = hc[2, 3], W0_tcl = cl[2, 3],
    W246 = hc[3, 1], W246_t = hc[3, 3], W246_tcl = cl[3, 3])
}

## ---- helper: Board meetings on the weekday calendar ------------------------
# a meeting on a weekend (2 Sunday meetings: 2008-03-16, 2020-03-15) is moved to the next weekday,
# the first day on which markets can react
to_weekday <- function(d) { d <- as.Date(d); wd <- weekdays(d)
  d + ifelse(wd == "Saturday", 2, ifelse(wd == "Sunday", 1, 0)) }
board_dr   <- sort(unique(to_weekday(board$date)))                                   # discount rate meetings
board_held <- sort(unique(to_weekday(board_all$date[board_all$status == "held"])))  # all Board meeting days held
# B_t = 1 if a Board meeting took place on one of days t-5..t-1 (weekdays)
B_after <- function(mdates) { m <- as.integer(weekdays %in% mdates)
  sapply(seq_along(m), function(i) as.integer(any(m[max(1, i - 5):max(1, i - 1)] == 1) & i > 1)) }
B_dr <- B_after(board_dr); B_all <- B_after(board_held)
on_board <- weekdays %in% board_dr

#############################################################################
## ---- Task 5: extreme days ---------------------------------------------------
# For each subsample: drop the 10 even-week days with the largest |excess return|, rerun task 2.
# "Share of effect" = 1 - coefficient without the 10 days / coefficient with them.
# Contribution = sum of the 10 returns / sum of all even-week returns in the subsample.
# Robustness: also drop the 10 most extreme odd-week days (symmetric trimming), so the result
# is not driven only by trimming one side.
events <- c(   # short labels for the dates that show up in the top-10 lists (see sources in README)
  "1997-10-27" = "Asian crisis, Dow -7% ('mini-crash')",
  "1997-10-28" = "Rebound after mini-crash",
  "1998-08-31" = "Russia default / LTCM, -7%",
  "1998-09-08" = "Greenspan hints at cuts, +5%",
  "1998-10-15" = "Intermeeting Fed cut (LTCM), +4%",
  "2000-03-16" = "Dot-com: rally after rate-hike fears ease",
  "2000-04-14" = "Dot-com crash, Nasdaq -10%",
  "2001-01-03" = "Intermeeting Fed cut 50 bp",
  "2000-01-04" = "Tech selloff, rate-hike fears, -4%",
  "2001-04-05" = "Tech rally on earnings, Nasdaq +9%",
  "2001-04-18" = "Intermeeting Fed cut 50 bp",
  "2001-09-17" = "Markets reopen after 9/11 (+ intermeeting cut)",
  "2002-07-24" = "Post-WorldCom/Enron rebound, Dow +6%",
  "2002-07-29" = "Rebound continues, +5%",
  "2008-09-15" = "Lehman bankruptcy",
  "2008-09-18" = "Reports of Treasury bailout plan (TARP)",
  "2008-09-19" = "TARP announced, short-sale ban",
  "2008-09-29" = "House rejects TARP, -9%",
  "2008-10-09" = "GFC selloff",
  "2008-10-13" = "G7/EU bank recapitalisation, +11%",
  "2008-10-15" = "GFC selloff, -9%",
  "2008-10-28" = "Rally before FOMC cut, +10%",
  "2008-11-12" = "Paulson drops TARP asset purchases, -5%",
  "2008-11-13" = "GFC rebound, +7%",
  "2008-11-20" = "GFC low, -7%",
  "2008-11-21" = "Geithner Treasury nomination leak, +6%",
  "2008-11-24" = "Citigroup rescue, +6%",
  "2008-12-01" = "NBER recession call, -9%",
  "2008-12-16" = "FOMC cuts to 0-0.25%, +5%",
  "2009-03-10" = "Citi 'profitable' memo, start of 2009 rally",
  "2009-03-23" = "Geithner toxic-asset plan (PPIP), +7%",
  "2011-08-08" = "US downgrade by S&P, -7%",
  "2011-08-09" = "FOMC 'mid-2013' guidance, +5%",
  "2011-08-10" = "Euro-crisis selloff",
  "2011-08-11" = "Rebound",
  "2020-02-27" = "COVID spreads outside China, -4%",
  "2020-03-02" = "Hopes of G7/central-bank action, +4%",
  "2020-03-09" = "COVID + oil price war, -8%",
  "2020-03-10" = "COVID rebound",
  "2020-03-12" = "COVID, -10% (worst since 1987)",
  "2020-03-13" = "COVID: national emergency, +9%",
  "2020-03-16" = "Fed cut to zero on Sunday 15.3., -12%",
  "2020-03-17" = "Rebound, +6%",
  "2020-03-18" = "COVID selloff",
  "2020-03-20" = "COVID selloff (lockdowns), -4%",
  "2020-03-24" = "Fed unlimited QE (23.3.) + fiscal deal, +9%",
  "2020-03-26" = "CARES Act passes Senate, +6%",
  "2020-04-01" = "COVID: weak data, -4%",
  "2020-04-06" = "COVID curve flattening hopes, +7%",
  "2020-06-11" = "COVID second-wave fears, -6%",
  "2022-11-10" = "CPI below expectations, +5.5%",
  "2025-04-03" = "'Liberation Day' tariffs, -5%",
  "2025-04-04" = "China retaliatory tariffs, -6%",
  "2025-04-09" = "90-day tariff pause, +9.5%",
  "2025-04-10" = "Tariff relief fades, -4%")

res5 <- list(); top5 <- list()
for (nm in names(samples)) {
  s  <- in_s(nm)
  ev <- which(s & E)
  drop10 <- ev[order(-abs(ret[ev]))][1:10]
  od <- which(s & !E)
  drop10o <- od[order(-abs(ret[od]))][1:10]
  s_ex  <- s; s_ex[drop10] <- FALSE
  s_ex2 <- s_ex; s_ex2[drop10o] <- FALSE
  full <- reg2(ret, s); ex <- reg2(ret, s_ex); ex2 <- reg2(ret, s_ex2)
  even_eff <- function(ss) coef(lm(ret[ss] ~ E[ss]))[2]        # even minus odd, one dummy
  res5[[nm]] <- data.frame(sample = nm, N = full["N"],
    W0 = full["W0"], W0_t = full["W0_t"], W246 = full["W246"], W246_t = full["W246_t"],
    W0_ex = ex["W0"], W0_ex_t = ex["W0_t"], W246_ex = ex["W246"], W246_ex_t = ex["W246_t"],
    W0_ex2 = ex2["W0"], W0_ex2_t = ex2["W0_t"], W246_ex2 = ex2["W246"], W246_ex2_t = ex2["W246_t"],
    even_eff = even_eff(s), even_eff_ex = even_eff(s_ex), even_eff_ex2 = even_eff(s_ex2),
    sum10_pct_of_even = 100 * sum(ret[drop10]) / sum(ret[ev]),
    n_pos10 = sum(ret[drop10] > 0))
  d <- as.character(weekdays[drop10])
  top5[[nm]] <- data.frame(sample = nm, rank = 1:10, date = d, ret = ret[drop10],
    cycle_day = day[drop10], week = week[drop10],
    fomc_day0 = weekdays[drop10] %in% meet,
    board_t5_t1 = if (weekdays[drop10][1] >= as.Date("2001-05-01")) B_dr[drop10] else NA,
    event = ifelse(d %in% names(events), events[d], "(not labelled)"))
}
tab5 <- do.call(rbind, res5); rownames(tab5) <- NULL
top5 <- do.call(rbind, top5); rownames(top5) <- NULL
top5$board_t5_t1[as.Date(top5$date) < as.Date("2001-05-21")] <- NA   # Board dates not public before 05/2001
cat("\n===== Task 5: regression without the 10 most extreme even-week days =====\n")
print(tab5, digits = 3, row.names = FALSE)
cat("\n===== Task 5: the 10 dropped days per subsample =====\n")
print(top5, digits = 3, row.names = FALSE)
write.csv(tab5, "out_5_7/tables/tab5_extreme_days_reg.csv", row.names = FALSE)
write.csv(top5, "out_5_7/tables/tab5_extreme_days_list.csv", row.names = FALSE)

# figure: even-week coefficient (W246) and W0 with and without the 10 days
png("out_5_7/figures/task5_extreme_days.png", width = 1000, height = 520, res = 110)
m <- rbind(tab5$W0, tab5$W0_ex, tab5$W246, tab5$W246_ex)
bp <- barplot(m, beside = TRUE, names.arg = tab5$sample, border = NA,
        col = c("#B2182B", "#F4A582", "#2166AC", "#92C5DE"),
        ylab = "Coefficient (% per day)", main = "Even-week dummies with and without the 10 most extreme even-week days",
        ylim = c(-0.12, 0.25))
abline(h = 0, col = "grey40")
legend("top", ncol = 2, bty = "n", fill = c("#B2182B", "#F4A582", "#2166AC", "#92C5DE"), border = NA,
       legend = c("Week 0, all days", "Week 0, without top 10", "Weeks 2,4,6, all days", "Weeks 2,4,6, without top 10"))
dev.off()

#############################################################################
## ---- Task 6: Treasury yields ------------------------------------------------
# DGS2 and DGS10 from FRED (percent). Placed on the same weekday calendar; on days without a
# quote (bond-market holidays, incl. Columbus and Veterans Day when stocks trade) the last
# yield is carried forward, so the change is 0 on that day, as for stock returns on holidays.
# Daily change in basis points.
y  <- merge(xts(order.by = weekdays), fred, all = c(TRUE, FALSE))
y  <- na.locf(y)
dy <- 100 * diff(y)                              # bp
dy2  <- as.numeric(dy$DGS2);  dy10 <- as.numeric(dy$DGS10)
dy2[is.na(dy2)] <- 0; dy10[is.na(dy10)] <- 0
fr <- fred[zoo::index(fred) >= as.Date("1994-01-01") & zoo::index(fred) <= as.Date("2026-09-30")]
cat("\nTask 6 data check: FRED rows 1994-09/2026:", nrow(fr), " missing DGS2:", sum(is.na(fr$DGS2)),
    " missing DGS10:", sum(is.na(fr$DGS10)), " (bond-market holidays; set to 0 change)\n")
yd <- data.frame(dDGS2 = dy2, dDGS10 = dy10)[weekdays >= as.Date("1994-01-01") & weekdays <= as.Date("2026-09-30"), ]
print(sapply(yd, function(x) c(mean = mean(x), sd = sd(x), min = min(x), max = max(x),
      skew = mean((x - mean(x))^3) / sd(x)^3)), digits = 3)

# past-week excess return (days t-5..t-1); quintile 1 = lowest 20% within each sample (paper, IA.II)
past5 <- c(NA, head(stats::filter(ret, rep(1, 5), sides = 1), -1))
samples6 <- c(samples, list("2009-2016" = c("2009-01-01", "2016-12-31")))   # ZLB period, IA.II Panel B
res6 <- list()
for (nm in names(samples6)) {
  s <- !is.na(week) & weekdays >= as.Date(samples6[[nm]][1]) & weekdays <= as.Date(samples6[[nm]][2])
  q1 <- past5 <= quantile(past5[s], 0.2, na.rm = TRUE)
  for (v in c("DGS2", "DGS10")) {
    yv <- if (v == "DGS2") dy2 else dy10
    r  <- reg2(yv, s)
    fe <- lm(yv[s] ~ E[s]); te <- coeftest(fe, vcov = vcovHC(fe, type = "HC1"))
    sn <- s & !q1; fn <- lm(yv[sn] ~ E[sn]); tn <- coeftest(fn, vcov = vcovHC(fn, type = "HC1"))
    sq <- s & q1;  fq <- lm(yv[sq] ~ E[sq]); tq <- coeftest(fq, vcov = vcovHC(fq, type = "HC1"))
    res6[[paste(nm, v)]] <- data.frame(sample = nm, yield = v, t(r),
      even = te[2, 1], even_t = te[2, 3],
      even_notQ1 = tn[2, 1], even_notQ1_t = tn[2, 3], even_Q1 = tq[2, 1], even_Q1_t = tq[2, 3],
      cum_even_bp_per_year = 252 * mean(yv[s & E]) * mean(E[s]),   # bp per year earned in even weeks
      cum_odd_bp_per_year  = 252 * mean(yv[s & !E]) * mean(!E[s]))
  }
}
tab6 <- do.call(rbind, res6); rownames(tab6) <- NULL
cat("\n===== Task 6: daily yield changes (bp) on week dummies =====\n")
print(tab6, digits = 3, row.names = FALSE)
write.csv(tab6, "out_5_7/tables/tab6_yields.csv", row.names = FALSE)

# figure: average 5-day yield change by cycle day (as the Figure 1 plot), 1994-2016 vs 2017-2026
cum5y <- function(x) { n <- length(x); out <- rep(NA, n); for (i in 1:(n - 4)) out[i] <- sum(x[i:(i + 4)]); out }
c2 <- cum5y(dy2); c10 <- cum5y(dy10)
png("out_5_7/figures/task6_yields_cycle.png", width = 1100, height = 520, res = 110)
par(mfrow = c(1, 2))
for (nm in c("1994-2016", "2017-2026")) {
  s <- in_s(nm)
  a2 <- tapply(c2[s], day[s], mean, na.rm = TRUE); a10 <- tapply(c10[s], day[s], mean, na.rm = TRUE); dd <- as.numeric(names(a2))
  plot(dd, a2, type = "l", lwd = 2, col = "#B2182B", ylim = range(c(a2, a10)), xlab = "Day in FOMC cycle",
       ylab = "Avg. 5-day yield change (bp)", main = nm)
  lines(dd, a10, lwd = 2, col = "#2166AC")
  rect(c(-1, 9, 19, 29), par("usr")[3], c(3, 13, 23, 33), par("usr")[4], col = "#00000010", border = NA)
  abline(h = 0, lty = 2)
  legend("topleft", bty = "n", lwd = 2, col = c("#B2182B", "#2166AC"), legend = c("2-year", "10-year"))
}
mtext("Shaded: even weeks 0, 2, 4, 6", side = 1, outer = TRUE, line = -1, cex = 0.8)
dev.off()

#############################################################################
## ---- Task 7: timing of Board meetings ----------------------------------------
samples7 <- list("2001/05-2016" = c("2001-05-01", "2016-12-31"),
                 "2001/05-2003" = c("2001-05-01", "2003-12-31"),
                 "2004-2016"    = c("2004-01-01", "2016-12-31"),
                 "2017-2026/09" = c("2017-01-01", "2026-09-30"),
                 "2001/05-2026/09" = c("2001-05-01", "2026-09-30"))
week_all <- ifelse(is.na(day_all), NA, ifelse(day_all > 33, 99,          # 99 = beyond day 33 (dropped)
            ifelse(day_all >= 4, (day_all + 1) %/% 5, ifelse(day_all >= -1, 0, -1))))
wk_levels <- c(-1, 0:6, 99)

timing <- function(mdates, label, Bv) {
  out <- list(); gaps <- list()
  for (nm in names(samples7)) {
    a <- as.Date(samples7[[nm]][1]); b <- as.Date(samples7[[nm]][2])
    if (a == as.Date("2001-05-01")) a <- as.Date("2001-05-02")    # first Board date in the data
    ss <- !is.na(week) & weekdays >= a + 7 & weekdays <= b         # B_t needs one week of meeting history
    md <- mdates[mdates >= a & mdates <= b]
    w  <- week_all[match(md, weekdays)]
    cnt <- table(factor(w, levels = wk_levels))
    # benchmark: share of all weekdays in the sample that fall in each week (uniform timing)
    base <- table(factor(week_all[weekdays >= a & weekdays <= b], levels = wk_levels))
    yrs <- as.numeric(b - a + 1) / 365.25
    g <- as.numeric(diff(md))                                   # calendar days between meeting days
    gaps[[nm]] <- g
    out[[nm]] <- data.frame(meetings = label, sample = nm, n = length(md), per_year = length(md) / yrs,
      t(setNames(as.numeric(100 * cnt / sum(cnt)), paste0("wk", c("m1", 0:6, "_drop")))),
      even_share = 100 * mean(w %in% c(0, 2, 4, 6)),
      even_share_uniform = 100 * sum(base[c("0", "2", "4", "6")]) / sum(base),
      gap_median = median(g), gap_14_share = 100 * mean(g %in% 13:15),
      gap_7_share = 100 * mean(g %in% 6:8),
      monday_share = 100 * mean(weekdays(md) == "Monday"),
      pre_fomc_share = 100 * mean(day_all[match(md, weekdays)] %in% -2:-1),   # Monday/Tuesday just before the FOMC
      day0_share = 100 * mean(md %in% meet),                                  # on the FOMC announcement day
      # what matters for the returns (task 8): how often a day follows a meeting (B_t = 1), even vs odd weeks
      B_even = 100 * mean(Bv[ss & E]), B_odd = 100 * mean(Bv[ss & !E]))
  }
  list(tab = do.call(rbind, out), gaps = gaps)
}
t7_dr  <- timing(board_dr,   "discount rate", B_dr)
t7_all <- timing(board_held, "all held", B_all)
tab7 <- rbind(t7_dr$tab, t7_all$tab); rownames(tab7) <- NULL
cat("\n===== Task 7: Board meetings per year and distribution over FOMC cycle weeks (% of meetings) =====\n")
print(tab7, digits = 3, row.names = FALSE)
write.csv(tab7, "out_5_7/tables/tab7_board_timing.csv", row.names = FALSE)

# meetings per calendar year (for the plot)
yr_dr  <- table(format(board_dr[board_dr <= as.Date("2026-09-30")], "%Y"))
yr_all <- table(format(board_held[board_held <= as.Date("2026-09-30")], "%Y"))
write.csv(data.frame(year = names(yr_all), all_held = as.numeric(yr_all),
                     discount_rate = as.numeric(yr_dr[names(yr_all)])), "out_5_7/tables/tab7_per_year.csv", row.names = FALSE)

png("out_5_7/figures/task7_board_weeks.png", width = 1100, height = 520, res = 110)
par(mfrow = c(1, 2))
for (L in list(list(t7_dr$tab, "Discount rate meetings"), list(t7_all$tab, "All Board meetings held"))) {
  tb <- L[[1]][L[[1]]$sample %in% c("2001/05-2003", "2004-2016", "2017-2026/09"), ]
  m  <- t(as.matrix(tb[, c("wkm1", paste0("wk", 0:6))])); colnames(m) <- tb$sample
  barplot(t(m), beside = TRUE, names.arg = c(-1, 0:6), border = NA, col = c("#D9D9D9", "#92C5DE", "#2166AC"),
          xlab = "Week in FOMC cycle (even weeks: 0, 2, 4, 6)", ylab = "% of meetings", main = L[[2]], ylim = c(0, 45))
  legend("topright", bty = "n", fill = c("#D9D9D9", "#92C5DE", "#2166AC"), border = NA, legend = tb$sample)
}
dev.off()

png("out_5_7/figures/task7_board_per_year.png", width = 1000, height = 480, res = 110)
yy <- as.numeric(names(yr_all))
plot(yy, as.numeric(yr_all), type = "b", pch = 16, col = "#2166AC", ylim = c(0, max(yr_all) * 1.1),
     xlab = "Year (2001 from May, 2026 to September)", ylab = "Meeting days per year", main = "Board meetings per year")
lines(yy, as.numeric(yr_dr[names(yr_all)]), type = "b", pch = 16, col = "#B2182B")
abline(h = 26, lty = 3, col = "grey40"); text(2008, 24, "biweekly = 26", cex = 0.8, col = "grey30")
legend("topright", bty = "n", col = c("#2166AC", "#B2182B"), pch = 16, lwd = 1,
       legend = c("All Board meetings held", "Discount rate meetings"))
dev.off()

# day-level distribution: where in the cycle are the discount rate meetings?
png("out_5_7/figures/task7_board_days.png", width = 1100, height = 560, res = 110)
par(mfrow = c(2, 1), mar = c(4, 4, 2.5, 1))
for (r in list(c("2001-05-02", "2016-12-31", "Discount rate meetings, 05/2001-2016"),
               c("2017-01-01", "2026-09-30", "Discount rate meetings, 2017-09/2026"))) {
  md <- board_dr[board_dr >= as.Date(r[1]) & board_dr <= as.Date(r[2])]
  cnt <- table(factor(pmin(day_all[match(md, weekdays)], 34), levels = -6:34))
  wk <- c(rep(-1, 5), rep(0, 5), rep(1:6, each = 5), 99)
  barplot(as.numeric(cnt), names.arg = c(-6:33, ">33"), border = NA, las = 2, cex.names = 0.7,
          col = ifelse(wk %in% c(0, 2, 4, 6), "#B2182B", "#2166AC"), main = r[3], ylab = "Meetings")
}
legend("topright", bty = "n", fill = c("#B2182B", "#2166AC"), border = NA, legend = c("even week", "odd week"))
mtext("Day in FOMC cycle", side = 1, line = 2.8)
dev.off()

save(tab5, top5, tab6, tab7, file = "out_5_7/results_5_7.RData")
