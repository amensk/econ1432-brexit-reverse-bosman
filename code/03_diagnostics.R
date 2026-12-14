# 03_diagnostics.R
# (a) event study re-based on the pre-period mean, (b) the age puzzle,
# (c) "sign and park": signings loaned straight back out, (d) England vs others by age band.
suppressMessages({library(data.table); library(fixest); library(ggplot2)})
ROOT  <- path.expand("~/Documents/ECON1432_brexit_football")
RAW   <- file.path(ROOT, "data/raw"); CLEAN <- file.path(ROOT, "data/clean")
FIG   <- file.path(ROOT, "output/figures"); TAB <- file.path(ROOT, "output/tables")
rdz <- function(p) fread(cmd = paste("gzcat", shQuote(p)))
BIG5 <- c("GB1", "ES1", "IT1", "L1", "FR1")
COL <- c(eng = "#2a78d6", other = "#eb6834", aqua = "#1baf7a",
         ink = "#0b0b0b", ink2 = "#52514e", grid = "#e6e5e0")
theme_paper <- theme_minimal(base_size = 10) +
  theme(panel.grid.minor = element_blank(), panel.grid.major.x = element_blank(),
        panel.grid.major.y = element_line(colour = COL[["grid"]], linewidth = 0.3),
        axis.text = element_text(colour = COL[["ink2"]]), axis.title = element_text(colour = COL[["ink2"]]),
        strip.text = element_text(colour = COL[["ink"]], face = "bold", hjust = 0),
        plot.title = element_text(colour = COL[["ink"]], face = "bold"),
        plot.subtitle = element_text(colour = COL[["ink2"]]),
        plot.caption = element_text(colour = COL[["ink2"]], hjust = 0, size = 7.5),
        legend.position = "top", legend.title = element_blank())
season_lab <- function(s) sprintf("%02d/%02d", s %% 100, (s + 1) %% 100)
sink(file.path(TAB, "03_diagnostics.txt"), split = TRUE)

panel <- rdz(file.path(CLEAN, "panel_club_season_group.csv.gz"))
tr    <- rdz(file.path(CLEAN, "transfers_in.csv.gz"))

## ---- (a) event study, coefficients expressed relative to the pre-period mean ----------
p5 <- panel[to_comp %in% BIG5 & season != 2020L & group %in% c("domestic", "eu", "noneu")]
p5[, `:=`(eng_eu = as.integer(to_comp == "GB1" & group == "eu"),
          eng_ne = as.integer(to_comp == "GB1" & group == "noneu"))]
m_es <- fepois(n ~ i(season, eng_eu, ref = 2019) + i(season, eng_ne, ref = 2019) |
                 to_team_id^group + season^group + to_team_id^season,
               data = p5, cluster = ~to_team_id)
b <- coef(m_es); V <- vcov(m_es)
rebase <- function(tag) {
  nm  <- grep(tag, names(b), value = TRUE)
  yrs <- as.integer(sub("^season::(\\d{4}):.*$", "\\1", nm))
  all_yrs <- sort(c(yrs, 2019L)); pre <- all_yrs[all_yrs <= 2019L]
  out <- lapply(all_yrs, function(y) {
    a <- setNames(rep(0, length(b)), names(b))
    if (y != 2019L) a[nm[yrs == y]] <- 1
    a[nm[yrs %in% pre]] <- a[nm[yrs %in% pre]] - 1 / length(pre)   # minus pre-period mean
    data.table(season = y, est = sum(a * b), se = sqrt(drop(t(a) %*% V %*% a)))
  })
  rbindlist(out)
}
es <- rbind(rebase("eng_eu")[, series := "EU signings"],
            rebase("eng_ne")[, series := "Non-EU signings"])
cat("== Event study re-based to pre-period mean (log points; England x group vs domestic & other big-5)\n")
print(dcast(es, season ~ series, value.var = c("est", "se")), digits = 2)
post_avg <- es[season >= 2021, .(post_mean = mean(est)), by = series]; print(post_avg)
dodge <- position_dodge(width = 0.4)
g <- ggplot(es, aes(season, est, colour = series)) +
  geom_hline(yintercept = 0, colour = COL[["ink2"]], linewidth = 0.3) +
  geom_vline(xintercept = 2020, linetype = "dashed", colour = COL[["ink2"]], linewidth = 0.3) +
  geom_errorbar(aes(ymin = est - 1.96 * se, ymax = est + 1.96 * se), width = 0, linewidth = 0.5, position = dodge) +
  geom_point(size = 1.9, position = dodge) +
  scale_colour_manual(values = c(COL[["eng"]], COL[["other"]])) +
  scale_x_continuous(breaks = 2014:2025, labels = season_lab) +
  labs(x = NULL, y = "Log points vs pre-2020 average",
       title = "English clubs' EU and non-EU signings, relative to domestic signings and the other big-5",
       subtitle = "PPML event study; club x group, season x group, club x season fixed effects; 95% CIs clustered by club.",
       caption = "Coefficients re-based so the 2014/15-2019/20 average is zero. 2020/21 omitted (COVID). 2025/26 = summer window only.") +
  theme_paper
ggsave(file.path(FIG, "fig2_event_study_flows.png"), g, width = 8, height = 3.6, dpi = 300, bg = "white")

## ---- (b) the age puzzle: raw means ----------------------------------------------------------
t5 <- tr[to_comp %in% BIG5 & covid == FALSE & group %in% c("domestic", "eu", "noneu")]
t5[, `:=`(league = fifelse(to_comp == "GB1", "England", "Other big-5"),
          period = fifelse(date >= as.IDate("2021-01-01"), "post", "pre"))]
cat("\n== Mean age at signing and share under 21, by group\n")
print(dcast(t5[!is.na(age), .(age = round(mean(age), 2), u21 = round(mean(age < 21), 3), n = .N),
               by = .(group, league, period)],
            group + league ~ period, value.var = c("age", "u21", "n")))

## ---- (c) sign and park: permanent signings loaned straight back out ------------------------
allt <- rdz(file.path(RAW, "salimt/transfer_history.csv.gz"))
allt[, date := as.IDate(transfer_date)]
loans_out <- allt[transfer_type == "Loan", .(player_id, from_team_id, loan_date = date, loan_to = to_team_name)]
perm <- t5[loan == FALSE, .(player_id, to_team_id, date, group, league, period, age, to_comp, season)]
pl <- loans_out[perm, on = .(player_id, from_team_id = to_team_id), allow.cartesian = TRUE,
                nomatch = NULL][loan_date >= date & loan_date <= date + 60L]
perm[, parked := FALSE]
perm[unique(pl[, .(player_id, to_team_id = from_team_id, date)]), on = .(player_id, to_team_id, date), parked := TRUE]
cat("\n== Share of permanent signings loaned out again within 60 days\n")
print(dcast(perm[, .(parked = round(mean(parked), 3), n = .N), by = .(group, league, period)],
            group + league ~ period, value.var = c("parked", "n")))
m_park <- feols(as.integer(parked) ~ i(group, as.integer(league == "England" & period == "post"), ref = "domestic") |
                  to_comp^season + group^season + to_comp^group + to_team_id,
                data = perm, cluster = ~to_team_id)
cat("\nDDD: probability a signing is parked on loan within 60 days\n"); print(coeftable(m_park))
cat("\nWhere England's parked post-2021 EU/non-EU signings went (top destinations):\n")
eng_park <- pl[perm[league == "England" & period == "post" & group %in% c("eu", "noneu")],
               on = .(player_id, from_team_id = to_team_id, date), nomatch = NULL]
print(eng_park[, .N, by = loan_to][order(-N)][1:15])

## ---- (d) age-band split of the flow effect --------------------------------------------------
t5[, ageband := fcase(age < 21, "under 21", age < 25, "21-24", age >= 25, "25+", default = NA_character_)]
cnt <- t5[!is.na(ageband), .N, by = .(to_team_id, season, group, ageband)]
grid <- unique(p5[, .(to_team_id, season, to_comp)])[, CJ_dummy := 1][
  CJ(group = c("domestic", "eu", "noneu"), ageband = c("under 21", "21-24", "25+"), CJ_dummy = 1),
  on = "CJ_dummy", allow.cartesian = TRUE][, CJ_dummy := NULL]
grid <- merge(grid, cnt, by = c("to_team_id", "season", "group", "ageband"), all.x = TRUE)
grid[is.na(N), N := 0L]
grid[, eng_post := as.integer(to_comp == "GB1" & season >= 2021L)]
cat("\n== PPML DDD by age band (coefficients on England x post x group, domestic = base)\n")
for (ab in c("under 21", "21-24", "25+")) {
  m <- fepois(N ~ i(group, eng_post, ref = "domestic") | to_team_id^group + season^group + to_team_id^season,
              data = grid[ageband == ab], cluster = ~to_team_id)
  cat(ab, ":\n"); print(round(coeftable(m)[, 1:2], 3))
}
sink()
