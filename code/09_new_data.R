# 09_new_data.R
# New data sources:
#  (A) FIFA world ranking history (github.com/Dato-Futbol/fifa-ranking): the pre-2021 permit rule
#      depended on the FIFA rank of the player's country. Players from countries ranked below 50
#      could not qualify automatically. Did they gain most in 2021? That separates "equal treatment"
#      from "a looser test for non-EU players".
#  (B) Champions League head-to-head results (dcaribou games): did English clubs get weaker
#      against Spanish, German, Italian and French clubs after losing free access to EU players?
#  (C) ONS long-term international migration by nationality (May 2026 release): does the whole
#      UK labour market show the same EU -> non-EU swap?
suppressMessages({library(data.table); library(fixest); library(ggplot2); library(readxl)})
ROOT  <- path.expand("~/Documents/ECON1432_brexit_football")
RAW   <- file.path(ROOT, "data/raw"); CLEAN <- file.path(ROOT, "data/clean")
FIG   <- file.path(ROOT, "output/figures"); TAB <- file.path(ROOT, "output/tables")
rdz <- function(p, ...) fread(cmd = paste("gzcat", shQuote(p)), ...)
src <- readLines(file.path(ROOT, "code/01_build_transfers.R"))
eval(parse(text = src[grep("^UK <-", src):(grep("^KEEP_LEAGUES", src))]))
COL <- c(eng = "#2a78d6", other = "#eb6834", aqua = "#1baf7a",
         ink = "#0b0b0b", ink2 = "#52514e", grid = "#e6e5e0")
theme_paper <- theme_minimal(base_size = 10) +
  theme(panel.grid.minor = element_blank(), panel.grid.major.x = element_blank(),
        panel.grid.major.y = element_line(colour = COL[["grid"]], linewidth = 0.3),
        axis.text = element_text(colour = COL[["ink2"]]), axis.title = element_text(colour = COL[["ink2"]]),
        plot.title = element_text(colour = COL[["ink"]], face = "bold"),
        plot.subtitle = element_text(colour = COL[["ink2"]]),
        plot.caption = element_text(colour = COL[["ink2"]], hjust = 0, size = 7.5),
        legend.position = "top", legend.title = element_blank())
sink(file.path(TAB, "09_new_data.txt"), split = TRUE)

## ---- (A) FIFA rank of the player's best non-EU nationality -------------------------------------
f <- fread(file.path(RAW, "extra/fifa_ranking_historical.csv"))
f[, date := as.IDate(date)]
f <- f[!is.na(total_points)]
f[, rank := frank(-total_points, ties.method = "min"), by = date]
# Transfermarkt spelling -> FIFA spelling; then FIFA names -> stable 3-letter code
tm2fifa <- c("Cote d'Ivoire" = "Côte d'Ivoire", "United States" = "USA", "Bosnia-Herzegovina" = "Bosnia and Herzegovina",
             "Korea, South" = "Korea Republic", "DR Congo" = "Congo DR", "Iran" = "IR Iran", "Southern Sudan" = "South Sudan",
             "China" = "China PR", "Cape Verde" = "Cape Verde Islands", "Hongkong" = "Hong Kong, China")
code <- unique(f[, .(team, team_short)])
rk <- f[, .(date, team_short, rank)]
setkey(rk, team_short, date)

tr <- rdz(file.path(CLEAN, "transfers_in.csv.gz"))
tr[, rowid := .I]
prof <- rdz(file.path(RAW, "salimt/player_profiles.csv.gz"), select = c("player_id", "citizenship"))
ne <- merge(tr[group == "noneu", .(row = rowid, player_id, date)], prof, by = "player_id")
ne <- ne[, .(cit = unlist(strsplit(citizenship, "\\s{2,}"))), by = .(row, player_id, date)]
ne[, cit := fifelse(cit %in% names(tm2fifa), tm2fifa[cit], cit)]
ne <- merge(ne, code, by.x = "cit", by.y = "team", all.x = TRUE)
ne <- ne[!is.na(team_short)]
ne[, rdate := pmin(date, as.IDate("2024-09-19"))]          # carry the last ranking forward
ne <- rk[ne, on = .(team_short, date = rdate), roll = TRUE, .(row, rank = x.rank)]
best <- ne[, .(fifa_rank = min(rank, na.rm = TRUE)), by = row]
tr[, fifa_rank := NA_integer_]
tr[best$row, fifa_rank := as.integer(best$fifa_rank)]
cat("Non-EU signings with a matched FIFA rank:", round(tr[group == "noneu", mean(!is.na(fifa_rank) & is.finite(fifa_rank))], 3), "\n")
tr[group == "noneu", band := fcase(fifa_rank <= 30L, "noneu_top30", fifa_rank <= 50L, "noneu_31_50",
                                   fifa_rank > 50L, "noneu_out50", default = "noneu_unranked")]
tr[group != "noneu", band := group]
b5 <- tr[to_comp %in% BIG5 & covid == FALSE & band %in% c("domestic", "eu", "noneu_top30", "noneu_31_50", "noneu_out50")]
cat("\nNon-EU signings by FIFA band of nationality (England vs other big-5, pre vs post):\n")
print(dcast(b5[grepl("noneu", band), .N, by = .(band, league = fifelse(to_comp == "GB1", "England", "Other"), post)],
            band ~ league + post, value.var = "N"))
# PPML DDD on club x season x band counts
cs <- unique(b5[, .(to_team_id, season, to_comp)])
grid <- CJ(to_team_id = unique(cs$to_team_id), season = unique(cs$season),
           band = c("domestic", "eu", "noneu_top30", "noneu_31_50", "noneu_out50"))
grid <- merge(grid, cs, by = c("to_team_id", "season"))
grid <- merge(grid, b5[, .N, by = .(to_team_id, season, band)], by = c("to_team_id", "season", "band"), all.x = TRUE)
grid[is.na(N), N := 0]
grid[, eng_post := as.integer(to_comp == "GB1" & season >= 2021L)]
m_fifa <- fepois(N ~ i(band, eng_post, ref = "domestic") | to_team_id^band + season^band + to_team_id^season,
                 data = grid[season != 2020L], cluster = ~to_team_id)
cat("\n== (A) PPML triple difference by FIFA band of the player's nationality (domestic = base)\n")
print(coeftable(m_fifa))
cat("Implied % changes:", paste(names(coef(m_fifa)), round(100 * (exp(coef(m_fifa)) - 1)), collapse = " | "), "\n")


## ---- (B) Champions League head-to-head ---------------------------------------------------------
g <- rdz(file.path(RAW, "dcaribou/games.csv.gz"),
         select = c("game_id", "competition_id", "season", "round", "date", "home_club_id", "away_club_id",
                    "home_club_goals", "away_club_goals"))
g <- g[competition_id == "CL" & !is.na(home_club_goals)]
clubs <- rdz(file.path(RAW, "dcaribou/clubs.csv.gz"), select = c("club_id", "domestic_competition_id"))
g <- merge(g, clubs[, .(home_club_id = club_id, hl = domestic_competition_id)], by = "home_club_id", all.x = TRUE)
g <- merge(g, clubs[, .(away_club_id = club_id, al = domestic_competition_id)], by = "away_club_id", all.x = TRUE)
# one row per English club in a match against a Spanish, German, Italian or French club
h2h <- rbind(g[hl == "GB1" & al %in% BIG5[-1], .(season, round, opp = al, gf = home_club_goals, ga = away_club_goals, home = 1L)],
             g[al == "GB1" & hl %in% BIG5[-1], .(season, round, opp = hl, gf = away_club_goals, ga = home_club_goals, home = 0L)])
h2h[, `:=`(pts = fcase(gf > ga, 3, gf == ga, 1, default = 0), gd = gf - ga, post = as.integer(season >= 2021L),
           ko = as.integer(!grepl("Group|League", round)))]
cat("\n== (B) English clubs vs Spanish/German/Italian/French clubs in the Champions League\n")
print(h2h[, .(games = .N, pts_per_game = round(mean(pts), 2), gd_per_game = round(mean(gd), 2)),
          by = .(period = fifelse(post == 1, "2021/22 on", "to 2020/21"))])
print(h2h[, .(games = .N, ppg = round(mean(pts), 2)), by = season][order(season)])
print(coeftable(feols(c(pts, gd) ~ post + home + ko | opp, h2h, vcov = "hetero")))
# also: other big-5 leagues against each other, as a benchmark for league-wide trends
oth <- rbind(g[hl %in% BIG5[-1] & al %in% BIG5[-1] & hl != al, .(season, lg = hl, gf = home_club_goals, ga = away_club_goals)],
             g[hl %in% BIG5[-1] & al %in% BIG5[-1] & hl != al, .(season, lg = al, gf = away_club_goals, ga = home_club_goals)])
oth[, pts := fcase(gf > ga, 3, gf == ga, 1, default = 0)]
cat("Benchmark: points per game of each continental league against the other three, pre vs post\n")
print(dcast(oth[, .(ppg = round(mean(pts), 2)), by = .(lg, post = season >= 2021L)], lg ~ post, value.var = "ppg"))

## ---- (C) ONS migration by nationality ------------------------------------------------------------
x <- read_xlsx(file.path(RAW, "extra/ons_ltim_may2026.xlsx"), sheet = "1", skip = 5)
x <- as.data.table(x)
setnames(x, c("flow", "period", "all", "british", "eu", "noneu"))
x <- x[flow == "Immigration" & grepl("^YE", period)]
x[, `:=`(eu = as.numeric(eu), noneu = as.numeric(noneu))]
x[, t := as.IDate(paste0("20", sub("^YE \\w{3} (\\d{2}).*$", "\\1", period), fcase(grepl("Mar", period), "-03-31", grepl("Jun", period), "-06-30", grepl("Sep", period), "-09-30", default = "-12-31")))]
x <- x[!is.na(t)]
x[, eu_share := eu / (eu + noneu)]
cat("\n== (C) ONS: immigration to the UK by nationality (thousands) and EU+ share of non-British immigration\n")
print(x[, .(period, eu = eu / 1e3, noneu = noneu / 1e3, eu_share = round(eu_share, 3))])
sink()

## ---- figures ---------------------------------------------------------------------------------------
# football vs the economy: EU share of foreign arrivals
fb <- tr[to_comp == "GB1" & group %in% c("eu", "noneu") & season %between% c(2014L, 2024L) & season != 2020L,
         .(eu_share = mean(group == "eu")), by = season]
fb[, t := as.IDate(paste0(season + 1L, "-06-30"))]
fb[, seg := season > 2020L]
x[, seg := TRUE]
both <- rbind(x[, .(t, eu_share, seg, series = "All UK immigration (ONS, year ending)")],
              fb[, .(t, eu_share, seg, series = "Premier League foreign signings (season)")])
gm <- ggplot(both, aes(t, eu_share, colour = series)) +
  geom_vline(xintercept = as.IDate("2021-01-01"), linetype = "dashed", colour = COL[["ink2"]], linewidth = 0.3) +
  geom_line(aes(group = interaction(series, seg)), linewidth = 0.7) + geom_point(size = 1.6) +
  scale_colour_manual(values = c(COL[["other"]], COL[["eng"]])) +
  scale_y_continuous(labels = function(v) paste0(round(100 * v), "%"), limits = c(0, 1)) +
  labs(x = NULL, y = "EU/EEA share of non-British arrivals",
       title = "The wider economy swapped EU for non-EU arrivals far more than football did",
       caption = "ONS long-term international migration, provisional (May 2026), immigration by nationality, EU+ / (EU+ + non-EU+).\nPremier League: share of foreign signings holding an EU/EEA/Swiss passport (Transfermarkt).") +
  theme_paper
ggsave(file.path(FIG, "fig6_economy_vs_football.png"), gm, width = 7, height = 3.6, dpi = 300, bg = "white")

## ---- (D) capped vs uncapped non-EU signings: easier test or equal treatment? ----------------------
sink(file.path(TAB, "09_new_data.txt"), append = TRUE, split = TRUE)
cp <- fread(cmd = paste("gzcat", shQuote(file.path(CLEAN, "signings_caps.csv.gz"))))
cp[, date := as.IDate(date)]
b5c <- merge(b5, cp, by = c("player_id", "date", "to_team_id"), all.x = TRUE)
b5c[, cgrp := fcase(group == "noneu" & capped_pre == 1, "noneu_capped",
                    group == "noneu" & capped_pre == 0, "noneu_uncapped",
                    group == "eu" & capped_pre == 1, "eu_capped",
                    group == "eu" & capped_pre == 0, "eu_uncapped",
                    group == "domestic", "domestic")]
b5c <- b5c[!is.na(cgrp)]
cat("\n== (D) Signings by capped status before the move (England vs other big-5, pre vs post)\n")
print(dcast(b5c[, .N, by = .(cgrp, league = fifelse(to_comp == "GB1", "England", "Other"), post)],
            cgrp ~ league + post, value.var = "N"))
gc2 <- CJ(to_team_id = unique(cs$to_team_id), season = unique(cs$season),
          cgrp = c("domestic", "eu_capped", "eu_uncapped", "noneu_capped", "noneu_uncapped"))
gc2 <- merge(gc2, cs, by = c("to_team_id", "season"))
gc2 <- merge(gc2, b5c[, .N, by = .(to_team_id, season, cgrp)], by = c("to_team_id", "season", "cgrp"), all.x = TRUE)
gc2[is.na(N), N := 0]
gc2[, eng_post := as.integer(to_comp == "GB1" & season >= 2021L)]
m_cap <- fepois(N ~ i(cgrp, eng_post, ref = "domestic") | to_team_id^cgrp + season^cgrp + to_team_id^season,
                data = gc2[season != 2020L], cluster = ~to_team_id)
print(coeftable(m_cap))
cat("Implied % changes:", paste(sub("cgrp::", "", names(coef(m_cap))), round(100 * (exp(coef(m_cap)) - 1)), collapse = " | "), "\n")
sink()

## ---- (E) EU signings by the FIFA rank of their EU nationality ---------------------------------------
sink(file.path(TAB, "09_new_data.txt"), append = TRUE, split = TRUE)
eu <- merge(tr[group == "eu", .(row = rowid, player_id, date)], prof, by = "player_id")
eu <- eu[, .(cit = unlist(strsplit(citizenship, "\\s{2,}"))), by = .(row, player_id, date)]
eu <- eu[cit %in% EU]
eu[, cit := fifelse(cit %in% names(tm2fifa), tm2fifa[cit], cit)]
eu[cit == "Czech Republic", cit := "Czechia"]
eu <- merge(eu, code, by.x = "cit", by.y = "team", all.x = TRUE)[!is.na(team_short)]
eu[, rdate := pmin(date, as.IDate("2024-09-19"))]
eu <- rk[eu, on = .(team_short, date = rdate), roll = TRUE, .(row, rank = x.rank)]
eub <- eu[, .(eu_rank = suppressWarnings(min(rank, na.rm = TRUE))), by = row]
tr[, eu_rank := NA_integer_]
tr[eub$row, eu_rank := as.integer(fifelse(is.finite(eub$eu_rank), eub$eu_rank, NA_real_))]
cat("\n== (E) EU signings by FIFA rank of their best EU nationality; matched share:",
    round(tr[group == "eu", mean(!is.na(eu_rank))], 3), "\n")
b5e <- tr[to_comp %in% BIG5 & covid == FALSE & group %in% c("domestic", "eu", "noneu")]
b5e[, egrp := fcase(group == "eu" & eu_rank <= 15L, "eu_top15", group == "eu" & eu_rank > 15L, "eu_rank16plus",
                    group == "domestic", "domestic", group == "noneu", "noneu")]
b5e <- b5e[!is.na(egrp)]
print(dcast(b5e[, .N, by = .(egrp, league = fifelse(to_comp == "GB1", "England", "Other"), post)],
            egrp ~ league + post, value.var = "N"))
ge <- CJ(to_team_id = unique(cs$to_team_id), season = unique(cs$season),
         egrp = c("domestic", "eu_top15", "eu_rank16plus", "noneu"))
ge <- merge(ge, cs, by = c("to_team_id", "season"))
ge <- merge(ge, b5e[, .N, by = .(to_team_id, season, egrp)], by = c("to_team_id", "season", "egrp"), all.x = TRUE)
ge[is.na(N), N := 0]
ge[, eng_post := as.integer(to_comp == "GB1" & season >= 2021L)]
m_eu <- fepois(N ~ i(egrp, eng_post, ref = "domestic") | to_team_id^egrp + season^egrp + to_team_id^season,
               data = ge[season != 2020L], cluster = ~to_team_id)
print(coeftable(m_eu))
cat("Implied % changes:", paste(sub("egrp::", "", names(coef(m_eu))), round(100 * (exp(coef(m_eu)) - 1)), collapse = " | "), "\n")
sink()
