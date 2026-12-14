# 07_caps_points.R
# (1) Senior international caps before each move (debut date approximated from the debut game ID).
# (2) Price regression with caps added: rent or unmeasured quality?
# (3) A stylised GBE points proxy and the dose-response test (H6): does the EU drop sit
#     among players who would likely fail the permit test?
# (4) Wild-cluster bootstrap (Rademacher, restricted null) for the headline EU-share DiD.
suppressMessages({library(data.table); library(fixest)})
ROOT  <- path.expand("~/Documents/ECON1432_brexit_football")
RAW   <- file.path(ROOT, "data/raw"); CLEAN <- file.path(ROOT, "data/clean")
TAB   <- file.path(ROOT, "output/tables")
rdz <- function(p, ...) fread(cmd = paste("gzcat", shQuote(p)), ...)
BIG5 <- c("GB1", "ES1", "IT1", "L1", "FR1")
BAND2 <- c("NL1", "PO1", "BE1", "TR1")   # FA GBE Band 2 (official lists; Brazil and Argentina are Band 3 to 2025/26)
BIG_SPENDERS <- c(11L, 31L, 148L, 281L, 631L, 762L, 985L)
sink(file.path(TAB, "07_caps_points.txt"), split = TRUE)
set.seed(20261217)

## ---- 1. dating senior caps ----------------------------------------------------------------
g <- rdz(file.path(RAW, "dcaribou/games.csv.gz"),
         select = c("game_id", "date", "competition_type", "home_club_id", "away_club_id"))
g[, d := as.numeric(as.IDate(date))]
# game IDs are assigned roughly in date order: map ID -> date by the median date in ID bins
setorder(g, game_id)
g[, bin := cut(game_id, unique(quantile(game_id, seq(0, 1, 0.005))), include.lowest = TRUE, labels = FALSE)]
cal <- g[, .(id = median(game_id), d = median(d)), by = bin]
cat(sprintf("Game-ID calibration: Spearman(id, date) = %.3f over %d games\n",
            g[, cor(game_id, d, method = "spearman")], nrow(g)))
id2date <- approxfun(cal$id, cal$d, rule = 2)

np <- rdz(file.path(RAW, "salimt/player_national_performances.csv.gz"))
tour <- g[competition_type == "national_team_competition", unique(c(home_club_id, away_club_id))]
team_max <- np[, .(max_caps = max(matches, na.rm = TRUE)), by = team_id]
senior <- team_max[team_id %in% tour | max_caps >= 50, team_id]
cat(sprintf("Senior national teams identified: %d (%d from tournament games, rest by max caps >= 50)\n",
            length(senior), length(intersect(senior, tour))))
sc <- np[team_id %in% senior & !is.na(debut_game_id) & matches > 0]
sc <- sc[, .SD[which.max(matches)], by = player_id]           # main senior team
sc[, debut := as.IDate(id2date(debut_game_id))]
cat(sprintf("Players with a dated senior debut: %d\n", nrow(sc)))

## ---- 2. attach to big-5 signings -----------------------------------------------------------
t5 <- rdz(file.path(CLEAN, "signings_big5_with_records.csv.gz"))
t5 <- merge(t5, sc[, .(player_id, caps_total = matches, debut)], by = "player_id", all.x = TRUE)
END <- as.IDate("2025-09-01")
t5[, capped_pre := as.integer(!is.na(debut) & debut < date)]
# caps before the move: career total spread evenly from debut to the data end (an approximation)
t5[, caps_pre := fifelse(capped_pre == 1,
                         caps_total * pmin(1, as.numeric(date - debut) / pmax(as.numeric(END - debut), 1)), 0)]
t5[, lcaps := log1p(caps_pre)]
t5[, lmv := log(mv)]
fwrite(t5[, .(player_id, date, to_team_id, capped_pre, caps_pre)], file.path(CLEAN, "signings_caps.csv.gz"))
cat("\nShare of big-5 signings capped before the move, by group and period (England vs other):\n")
print(dcast(t5[group %in% c("eu", "noneu"), .(capped = round(mean(capped_pre), 3)),
               by = .(group, eng = fifelse(eng == 1, "England", "Other big-5"), post)],
            group + eng ~ post, value.var = "capped"))

fe <- "| to_comp^season + group^season + to_comp^group + to_team_id + main_position"
cat("\n== Quality-adjusted price, with and without caps (EU x England x post, domestic = base)\n")
p0 <- feols(as.formula(paste("lmv ~ i(group, eng_post, ref = 'domestic') + pre_eb + pre1 + age + I(age^2)", fe)),
            data = t5, cluster = ~to_team_id)
p1 <- feols(as.formula(paste("lmv ~ i(group, eng_post, ref = 'domestic') + pre_eb + pre1 + age + I(age^2) + capped_pre + lcaps", fe)),
            data = t5, cluster = ~to_team_id)
p2 <- feols(as.formula(paste("lmv ~ i(group, eng_post, ref = 'domestic') + pre_eb + pre1 + age + I(age^2) + capped_pre + lcaps + i(sell_band)", fe)),
            data = t5, cluster = ~to_team_id)
etable(p0, p1, p2, keep = c("eng_post", "capped_pre", "lcaps"), digits = 3, fitstat = ~ n + r2,
       headers = c("record only", "+ caps", "+ caps + selling league"))
cat("\n== Did EU signings to England become more capped? (DDD on capped_pre and caps)\n")
fe2 <- "| to_comp^season + group^season + to_comp^group + to_team_id"
etable(feols(as.formula(paste("capped_pre ~ i(group, eng_post, ref = 'domestic')", fe2)), t5, cluster = ~to_team_id),
       feols(as.formula(paste("lcaps ~ i(group, eng_post, ref = 'domestic')", fe2)), t5, cluster = ~to_team_id),
       digits = 3, fitstat = ~n)

## ---- 3. stylised GBE points proxy -----------------------------------------------------------
# Minutes at the selling club: dcaribou share where covered, else starts/34 from salimt.
perf <- rdz(file.path(RAW, "salimt/player_performances.csv.gz"),
            select = c("player_id", "season_name", "competition_id", "team_id", "nb_on_pitch", "subed_in"))
yy <- as.integer(substr(perf$season_name, 1, 2)); perf[, season := fifelse(yy >= 50L, 1900L + yy, 2000L + yy)]
perf[, starts := pmax(nb_on_pitch - subed_in, 0, na.rm = TRUE)]
fb <- perf[, .(fb_share = pmin(sum(starts, na.rm = TRUE) / 34, 1)), by = .(player_id, sell_season = season, from_comp = competition_id)]
t5 <- merge(t5, fb, by = c("player_id", "sell_season", "from_comp"), all.x = TRUE)
t5[, mins_sh := fifelse(!is.na(pre1), pre1, fifelse(!is.na(fb_share), fb_share, 0))]
# Points: international (0/5/10), selling-league band (0/2/4/6), club minutes x band (0-6)
t5[, band := fcase(from_comp %in% BIG5, 1L, from_comp %in% BAND2, 2L, sell_band %in% c("other_top"), 3L, default = 4L)]
t5[, pts_int := fcase(caps_pre >= 10, 10, caps_pre >= 1, 5, default = 0)]
t5[, pts_band := c(6, 4, 2, 0)[band]]
t5[, pts_min := fcase(mins_sh >= 0.6, 6, mins_sh >= 0.3, 3, default = 0) * c(1, 0.75, 0.5, 0)[band]]
t5[, pts := pts_int + pts_band + pts_min]
t5[, likely_pass := as.integer(pts >= 15 | caps_pre >= 10)]
cat("\nShare 'likely pass' among foreign signings to the other big-5 (where the rule never applied), by group:\n")
print(t5[eng == 0 & group %in% c("eu", "noneu"), .(likely_pass = round(mean(likely_pass), 3), n = .N), by = group])
cat("Share 'likely pass' among signings to England, by group and period:\n")
print(dcast(t5[eng == 1 & group %in% c("eu", "noneu"), .(lp = round(mean(likely_pass), 3)), by = .(group, post)],
            group ~ post, value.var = "lp"))

# Dose-response: club x season x group x pass-category counts, PPML DDD within each category
t5[, cat := fifelse(likely_pass == 1, "pass", "fail")]
grid <- CJ(to_team_id = unique(t5$to_team_id), season = unique(t5$season),
           group = c("domestic", "eu", "noneu"), cat = c("pass", "fail"))
cs <- unique(t5[, .(to_team_id, season, to_comp)])          # club-seasons actually in a big-5 league
grid <- merge(grid, cs, by = c("to_team_id", "season"))
cnt <- t5[, .N, by = .(to_team_id, season, group, cat)]
grid <- merge(grid, cnt, by = c("to_team_id", "season", "group", "cat"), all.x = TRUE)
grid[is.na(N), N := 0]
grid[, eng_post := as.integer(to_comp == "GB1" & season >= 2021L)]
cat("\n== H6 dose-response: PPML DDD (domestic = base) separately for likely-fail and likely-pass signings\n")
h6 <- lapply(c("fail", "pass"), function(k)
  fepois(N ~ i(group, eng_post, ref = "domestic") | to_team_id^group + season^group + to_team_id^season,
         data = grid[cat == k & season != 2020L], cluster = ~to_team_id))
etable(h6, headers = c("likely fail", "likely pass"), digits = 3, fitstat = ~n)
cat("\n== H6 composition: EU share of foreign signings, England x post, by pass category (LPM, club + season FE)\n")
f5 <- t5[group %in% c("eu", "noneu")]; f5[, is_eu := as.integer(group == "eu")]
etable(lapply(c("fail", "pass"), function(k) feols(is_eu ~ eng_post | to_team_id + season, f5[cat == k], cluster = ~to_team_id)),
       headers = c("likely fail", "likely pass"), digits = 3, fitstat = ~n)
cat("Difference fail minus pass (pooled, interaction with category-specific FE):\n")
print(coeftable(feols(is_eu ~ eng_post * i(cat, ref = "pass") | to_team_id^cat + season^cat, f5, cluster = ~to_team_id))[1:2, ])
cat("Likely-pass share of EU signings, other big-5, by period:\n")
print(t5[eng == 0 & group == "eu", .(lp = round(mean(likely_pass), 3)), by = post])
# Robustness of the proxy: caps-only split (any senior cap before the move)
cat("\n== Same, split by capped before the move (no points arithmetic)\n")
etable(lapply(0:1, function(k) feols(is_eu ~ eng_post | to_team_id + season, f5[capped_pre == k], cluster = ~to_team_id)),
       headers = c("uncapped", "capped"), digits = 3, fitstat = ~n)

## ---- 4. wild-cluster bootstrap for the headline DiD ------------------------------------------
tr <- rdz(file.path(CLEAN, "transfers_in.csv.gz"))
fo <- tr[group %in% c("eu", "noneu") & to_comp %in% BIG5 & covid == FALSE]
fo[, `:=`(is_eu = as.integer(group == "eu"), eng_post = as.integer(to_comp == "GB1" & date >= as.IDate("2021-01-01")))]
wcb <- function(d, B = 1999) {
  m  <- feols(is_eu ~ eng_post | to_team_id + season, d, cluster = ~to_team_id)
  t0 <- tstat(m)[["eng_post"]]
  m0 <- feols(is_eu ~ 1 | to_team_id + season, d)                # restricted model (null: effect = 0)
  d[, `:=`(yhat0 = fitted(m0), e0 = resid(m0))]
  cl <- unique(d$to_team_id)
  tb <- vapply(seq_len(B), function(b) {
    w <- setNames(sample(c(-1, 1), length(cl), replace = TRUE), cl)
    d[, ystar := yhat0 + e0 * w[as.character(to_team_id)]]
    tstat(feols(ystar ~ eng_post | to_team_id + season, d, cluster = ~to_team_id))[["eng_post"]]
  }, numeric(1))
  c(est = coef(m)[["eng_post"]], t = t0, p_boot = mean(abs(tb) >= abs(t0)), clusters = length(cl))
}
cat("\n== Wild-cluster bootstrap (Rademacher, 1,999 draws, restricted null), EU share DiD\n")
print(round(rbind(all = wcb(copy(fo)), no_big7 = wcb(copy(fo[!to_team_id %in% BIG_SPENDERS]))), 4))
sink()
