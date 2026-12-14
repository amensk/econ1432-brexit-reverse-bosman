# 04_performance.R
# Quality without prices (Kotz, 28 Oct): playing-time records from match data,
# multi-season averages with empirical-Bayes shrinkage, "hot season" mean reversion,
# realised minutes after the move, and the domestic-minutes outcome (H3).
suppressMessages({library(data.table); library(fixest); library(ggplot2)})
ROOT  <- path.expand("~/Documents/ECON1432_brexit_football")
RAW   <- file.path(ROOT, "data/raw"); CLEAN <- file.path(ROOT, "data/clean")
FIG   <- file.path(ROOT, "output/figures"); TAB <- file.path(ROOT, "output/tables")
rdz <- function(p, ...) fread(cmd = paste("gzcat", shQuote(p)), ...)
BIG5 <- c("GB1", "ES1", "IT1", "L1", "FR1")
COVERED <- c("GB1", "ES1", "IT1", "L1", "FR1", "NL1", "PO1", "BE1", "SC1", "TR1", "GR1", "DK1", "RU1", "UKR1")
BIG_SPENDERS <- c(11L, 31L, 148L, 281L, 631L, 762L, 985L)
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
sink(file.path(TAB, "04_performance.txt"), split = TRUE)

## ---- 1. league minutes by player, club and season (dcaribou match data) ---------------
g <- rdz(file.path(RAW, "dcaribou/games.csv.gz"),
         select = c("game_id", "competition_id", "season", "home_club_id", "away_club_id", "competition_type"))
gl <- g[competition_type == "domestic_league" & competition_id %in% COVERED & season %between% c(2010L, 2025L)]
cg <- rbind(gl[, .(club_id = home_club_id, season, competition_id)],
            gl[, .(club_id = away_club_id, season, competition_id)])[, .(games = .N), by = .(club_id, season, competition_id)]
a <- rdz(file.path(RAW, "dcaribou/appearances.csv.gz"),
         select = c("game_id", "player_id", "player_club_id", "minutes_played", "goals", "assists"))
a <- a[gl[, .(game_id, season, competition_id)], on = "game_id", nomatch = NULL]
pcs <- a[, .(mins = sum(minutes_played), ga = sum(goals + assists)),
         by = .(player_id, club_id = player_club_id, season, competition_id)]
pcs <- merge(pcs, cg, by = c("club_id", "season", "competition_id"))
pcs[, share := pmin(mins / (90 * games), 1)]
rm(a); invisible(gc())

# player-season share across all covered-league clubs
ps <- pcs[, .(share = pmin(sum(mins) / (90 * max(games)), 1), mins = sum(mins), ga = sum(ga),
              comp = competition_id[which.max(mins)]), by = .(player_id, season)]

# zero-minute seasons: player listed in a covered league squad (salimt) but never played
perf <- rdz(file.path(RAW, "salimt/player_performances.csv.gz"),
            select = c("player_id", "season_name", "competition_id", "nb_in_group"))
perf <- perf[competition_id %in% COVERED & nb_in_group > 0]
yy <- as.integer(substr(perf$season_name, 1, 2)); perf[, season := fifelse(yy >= 50L, 1900L + yy, 2000L + yy)]
squad <- unique(perf[season %between% c(2010L, 2025L), .(player_id, season, comp_sq = competition_id)], by = c("player_id", "season"))
ps <- merge(ps, squad, by = c("player_id", "season"), all = TRUE)
ps[is.na(share), `:=`(share = 0, mins = 0, ga = 0, comp = comp_sq)]
ps[, comp_sq := NULL]
cat("player-seasons in covered leagues:", nrow(ps), " zero-minute share:", round(ps[, mean(share == 0)], 3), "\n")

## ---- 2. empirical-Bayes weight: how much of a season's share is persistent? -------------
# Var(share) splits into a persistent player component and a season-to-season component.
pv <- ps[season %between% c(2012L, 2024L)][, .(m = mean(share), v = var(share), T = .N), by = player_id][T >= 3]
var_within  <- mean(pv$v)
var_between <- var(pv$m) - var_within / mean(pv$T)
k <- var_within / var_between
cat(sprintf("\nVariance within player (season to season): %.4f | between players: %.4f | k = %.2f\n",
            var_within, var_between, k))
cat(sprintf("Weight on own record: 1 season %.2f, 2 seasons %.2f, 3 seasons %.2f\n", 1/(1+k), 2/(2+k), 3/(3+k)))
# lag-1 autocorrelation of share (how much of a good season carries over)
setkey(ps, player_id, season)
ps[, share_next := shift(share, -1), by = player_id]
ps[, season_next := shift(season, -1), by = player_id]
ac <- ps[season_next == season + 1L & share > 0, cor(share, share_next)]
cat(sprintf("Correlation of playing-time share in consecutive seasons (players who played): %.2f\n", ac))

## ---- 3. attach pre- and post-move records to big-5 signings ------------------------------
tr <- rdz(file.path(CLEAN, "transfers_in.csv.gz"))
t5 <- tr[to_comp %in% BIG5 & covid == FALSE & group %in% c("domestic", "eu", "noneu")]
t5[, `:=`(eng = as.integer(to_comp == "GB1"), post = as.integer(date >= as.IDate("2021-01-01")))]
t5[, eng_post := eng * post]
t5[, s_pre := season - 1L]
t5[, s_post1 := fifelse(window == "summer", season, season + 1L)]
look <- function(dt, s_col, name) {
  x <- ps[, .(player_id, season, share)]
  setnames(x, c("season", "share"), c(s_col, name))
  merge(dt, x, by = c("player_id", s_col), all.x = TRUE)
}
t5 <- look(t5, "s_pre", "pre1")
t5[, s_pre2 := s_pre - 1L]; t5 <- look(t5, "s_pre2", "pre2")
t5[, s_pre3 := s_pre - 2L]; t5 <- look(t5, "s_pre3", "pre3")
t5[, n_pre := (!is.na(pre1)) + (!is.na(pre2)) + (!is.na(pre3))]
t5[, pre_avg := rowMeans(cbind(pre1, pre2, pre3), na.rm = TRUE)]
t5[n_pre == 0, pre_avg := NA_real_]
t5[, hot := pre1 - rowMeans(cbind(pre2, pre3), na.rm = TRUE)]
t5[is.na(pre2) & is.na(pre3), hot := NA_real_]
# shrink toward the mean for the player's age band x position (empirical Bayes)
t5[, ageband := fcase(age < 21, "u21", age < 25, "21-24", age < 29, "25-28", age >= 29, "29+", default = "na")]
t5[, cell_mean := mean(pre_avg, na.rm = TRUE), by = .(ageband, main_position)]
t5[, pre_eb := fifelse(n_pre > 0, (n_pre / (n_pre + k)) * pre_avg + (k / (n_pre + k)) * cell_mean, NA_real_)]
# realised: minutes at the signing club in the first full season, and anywhere in covered leagues
dest <- pcs[, .(player_id, to_team_id = club_id, s_post1 = season, post1_dest = share)]
dest <- dest[, .(post1_dest = max(post1_dest)), by = .(player_id, to_team_id, s_post1)]
t5 <- merge(t5, dest, by = c("player_id", "to_team_id", "s_post1"), all.x = TRUE)
t5[is.na(post1_dest) & s_post1 <= 2025L, post1_dest := 0]
t5 <- look(t5, "s_post1", "post1_any")
t5[, drop1 := post1_any - pre1]
cat("\nCoverage among big-5 signings: has pre1", round(t5[, mean(!is.na(pre1))], 2),
    "| has 3-season record", round(t5[, mean(n_pre == 3)], 2),
    "| hot defined", round(t5[, mean(!is.na(hot))], 2), "\n")
fwrite(t5, file.path(CLEAN, "signings_big5_with_records.csv.gz"))

## ---- 4. mean reversion in the data ----------------------------------------------------------
cat("\n== Regression to the mean: change after the move on the pre-move 'hot season'\n")
m_rtm <- feols(drop1 ~ hot + pre_avg | to_comp^season + s_pre, data = t5, cluster = ~to_team_id)
print(coeftable(m_rtm))

## ---- 5. who gets signed, measured by records rather than prices (DDD, domestic = base) ----
fe <- "| to_comp^season + group^season + to_comp^group + to_team_id"
ddd <- function(y, d = t5) feols(as.formula(paste(y, "~ i(group, eng_post, ref = 'domestic')", fe)),
                                 data = d, cluster = ~to_team_id)
cat("\n== DDD on records and outcomes (all ages)\n")
etable(ddd("pre_eb"), ddd("pre1"), ddd("hot"), ddd("n_pre"), ddd("post1_dest"), ddd("drop1"),
       headers = c("record (EB)", "last season", "hot season", "seasons observed", "realised at club", "change after move"),
       digits = 3, fitstat = ~n)
t5[, lmv := log(mv)]
cat("\n== Same, players aged 25+ at signing\n")
o25 <- t5[age >= 25]
etable(ddd("pre_eb", o25), ddd("pre1", o25), ddd("hot", o25), ddd("post1_dest", o25), ddd("lmv", o25),
       headers = c("record (EB)", "last season", "hot season", "realised at club", "log market value"),
       digits = 3, fitstat = ~n)
cat("\n== Price holding the record fixed (quality-adjusted price), all ages\n")
m_qp <- feols(lmv ~ i(group, eng_post, ref = "domestic") + pre_eb + pre1 + age + I(age^2) |
                to_comp^season + group^season + to_comp^group + to_team_id + main_position,
              data = t5, cluster = ~to_team_id)
print(coeftable(m_qp)[1:2, ])

## ---- 6. H3: domestic players' share of league minutes, club-season level -----------------
prof <- rdz(file.path(RAW, "salimt/player_profiles.csv.gz"), select = c("player_id", "citizenship"))
UKN <- c("England", "Scotland", "Wales", "Northern Ireland", "United Kingdom")
dom_country <- c(GB1 = "UK", ES1 = "Spain", IT1 = "Italy", L1 = "Germany", FR1 = "France")
mm <- pcs[competition_id %in% BIG5 & season %between% c(2014L, 2025L)]
mm <- merge(mm, prof, by = "player_id", all.x = TRUE)
mm[, cits := strsplit(fifelse(is.na(citizenship), "", citizenship), "\\s{2,}")]
mm[, dom := mapply(function(cc, l) if (l == "GB1") any(cc %in% UKN) else dom_country[[l]] %in% cc, cits, competition_id)]
club_min <- mm[, .(dom_share = sum(mins * dom) / sum(mins), known = mean(!is.na(citizenship))),
               by = .(club_id, season, competition_id)]
club_min[, `:=`(eng = as.integer(competition_id == "GB1"), post = as.integer(season >= 2021L))]
cat("\n== H3: domestic share of league minutes (club-season), England vs other big-5\n")
print(dcast(club_min[season != 2020L, .(dom = round(mean(dom_share), 3)),
                     by = .(league = fifelse(eng == 1, "England", "Other big-5"), post)],
            league ~ post, value.var = "dom"))
m_h3 <- feols(dom_share ~ eng:post | club_id + season, data = club_min[season != 2020L], cluster = ~club_id)
m_h3_nobig <- feols(dom_share ~ eng:post | club_id + season,
                    data = club_min[season != 2020L & !club_id %in% BIG_SPENDERS], cluster = ~club_id)
etable(m_h3, m_h3_nobig, headers = c("all clubs", "no big-7"), digits = 3)
fig3 <- club_min[, .(y = mean(dom_share)), by = .(season, league = fifelse(eng == 1, "England (Premier League)", "Spain, Germany, Italy, France"))]
g3 <- ggplot(fig3, aes(season, y, colour = league)) +
  geom_vline(xintercept = 2020.5, linetype = "dashed", colour = COL[["ink2"]], linewidth = 0.3) +
  geom_line(linewidth = 0.7) + geom_point(size = 1.6) +
  scale_colour_manual(values = c(COL[["eng"]], COL[["other"]])) +
  scale_y_continuous(labels = function(x) paste0(round(100 * x), "%")) +
  scale_x_continuous(breaks = seq(2014, 2025, 1), labels = season_lab) +
  labs(x = NULL, y = "Share of league minutes", title = "Domestic players' share of league minutes",
       subtitle = "Average across clubs; domestic = holds the league country's citizenship (UK nations for England).",
       caption = "Source: Transfermarkt match data via dcaribou/transfermarkt-datasets; citizenships via salimt.") +
  theme_paper
ggsave(file.path(FIG, "fig3_domestic_minutes.png"), g3, width = 7, height = 3.4, dpi = 300, bg = "white")
sink()
