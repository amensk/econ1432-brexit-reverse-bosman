# 08_extensions.R
# Four extensions that turn the paper's claims into tests.
#  (A) The price of quality: did English clubs pay more or less per unit of playing time,
#      for foreign and for domestic players? Plus a back-of-envelope permit rent.
#  (B) Routing ("points laundering"): do non-EU players now reach England via a stepping-stone
#      club in a European league?
#  (C) Incidence: market values of English players in England (protection should raise them)
#      and of EU players in leagues that used to sell to England.
#  (D) The mirror: UK players became non-EU in the EU. What happened to their moves?
suppressMessages({library(data.table); library(fixest); library(ggplot2)})
ROOT  <- path.expand("~/Documents/ECON1432_brexit_football")
RAW   <- file.path(ROOT, "data/raw"); CLEAN <- file.path(ROOT, "data/clean")
FIG   <- file.path(ROOT, "output/figures"); TAB <- file.path(ROOT, "output/tables")
rdz <- function(p, ...) fread(cmd = paste("gzcat", shQuote(p)), ...)
# country sets and league-country map, taken verbatim from 01_build_transfers.R
src <- readLines(file.path(ROOT, "code/01_build_transfers.R"))
eval(parse(text = src[grep("^UK <-", src):(grep("^KEEP_LEAGUES", src))]))
BIG_SPENDERS <- c(11L, 31L, 148L, 281L, 631L, 762L, 985L)
NONEUROPE <- c("BRA1", "BRA2", "BCP1", "AR1N", "ARG1", "ARGC", "ARG2", "MLS1", "USL", "MEX1", "MEXA",
               "MEX2", "MEXB", "JAP1", "JAP2", "JL11", "JL12", "AUS1", "CSL", "QSL", "RSK1", "RSK2",
               "CLO", "COL1", "URU1", "CLPD", "PR1", "PER1", "EC1", "SA1", "UAE1", "EGY1", "MAR1", "TUN1")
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
sink(file.path(TAB, "08_extensions.txt"), split = TRUE)

t5 <- rdz(file.path(CLEAN, "signings_big5_with_records.csv.gz"))
t5[, lmv := log(mv)]
t5[, foreign := group %in% c("eu", "noneu")]

## ---- (A) price of quality ---------------------------------------------------------------
cat("== (A1) Log market value at signing, England x post, holding record, age and position fixed\n")
pq <- function(d) feols(lmv ~ eng_post + pre_eb + pre1 + age + I(age^2) | to_team_id + season + main_position,
                        d, cluster = ~to_team_id)
etable(pq(t5[foreign == TRUE]), pq(t5[group == "eu"]), pq(t5[group == "noneu"]), pq(t5[group == "domestic"]),
       pq(t5[foreign == TRUE & !to_team_id %in% BIG_SPENDERS]),
       headers = c("all foreign", "EU", "non-EU", "domestic", "foreign, no big-7"),
       keep = "eng_post", digits = 3, fitstat = ~n)
cat("\n== (A2) What a euro buys: realised minutes share at the buying club, holding price fixed\n")
wb <- function(d) feols(post1_dest ~ eng_post + lmv + pre_eb + age + I(age^2) | to_team_id + season + main_position,
                        d, cluster = ~to_team_id)
etable(wb(t5[foreign == TRUE]), wb(t5[group == "eu"]), wb(t5[group == "noneu"]), wb(t5[group == "domestic"]),
       headers = c("all foreign", "EU", "non-EU", "domestic"), keep = c("eng_post", "lmv"), digits = 3, fitstat = ~n)

cat("\n== (A3) Back-of-envelope permit rent on EU signings to England, seasons 2021/22-2024/25\n")
eu_post <- t5[eng == 1 & group == "eu" & post == 1 & season %between% c(2021L, 2024L) & !is.na(mv)]
for (b in c(0.213, 0.195, 0.166)) {
  rent <- eu_post[, sum(mv * (1 - exp(-b)))] / 4
  cat(sprintf("premium %.3f -> rent EUR %.0f million per season (on %d signings, total value EUR %.0f m per season)\n",
              b, rent / 1e6, nrow(eu_post), eu_post[, sum(mv)] / 4e6))
}

## ---- (B) routing through European stepping stones -----------------------------------------
cat("\n== (B) Routing of non-EU signings\n")
th <- rdz(file.path(RAW, "salimt/transfer_history.csv.gz"),
          select = c("player_id", "transfer_date", "from_team_id", "to_team_id", "transfer_type"))
th <- th[transfer_type %in% c("Transfer", "Loan")]
th[, pdate := as.IDate(transfer_date)]
th[, pseason := fifelse(month(pdate) >= 6L, year(pdate), year(pdate) - 1L)]
tcs <- rdz(file.path(RAW, "salimt/team_competitions_seasons.csv.gz"),
           select = c("club_id", "season_id", "competition_id", "season_league_level_level_number"))
setorder(tcs, club_id, season_id, season_league_level_level_number)
tcs <- unique(tcs, by = c("club_id", "season_id"))
th <- merge(th, tcs[, .(from_team_id = club_id, pseason = season_id + 1L, prev_origin_comp = competition_id)],
            by = c("from_team_id", "pseason"), all.x = TRUE)
# the move that brought the player to the selling club
prev <- th[, .(player_id, from_main = to_team_id, pdate, prev_origin_comp)]
setorder(prev, player_id, from_main, pdate)
nn <- t5[group == "noneu", .(player_id, from_main, date, sig = .I)]
nn <- prev[nn, on = .(player_id, from_main, pdate < date), mult = "last",
           .(sig = i.sig, pdate = x.pdate, prev_origin_comp = x.prev_origin_comp)]
t5[, `:=`(prev_date = as.IDate(NA), prev_origin = NA_character_)]
t5[group == "noneu", `:=`(prev_date = nn$pdate, prev_origin = nn$prev_origin_comp)]
t5[, from_noneurope := from_comp %in% NONEUROPE]
t5[, from_euro_feeder := !(from_comp %in% c(NONEUROPE, BIG5)) & !is.na(from_comp) & from_comp != ""]
t5[, stepping_stone := as.integer(from_euro_feeder & !is.na(prev_origin) & prev_origin %in% NONEUROPE &
                                    as.numeric(date - prev_date) <= 730)]
nE <- t5[group == "noneu"]
cat("Non-EU signings: share direct from outside Europe / via a European feeder club / stepping stone (<=2 yrs from outside Europe)\n")
print(nE[, .(direct_outside = round(mean(from_noneurope), 3), euro_feeder = round(mean(from_euro_feeder), 3),
             stepping_stone = round(mean(stepping_stone), 3), n = .N),
         by = .(league = fifelse(eng == 1, "England", "Other big-5"), post)][order(league, post)])
etable(feols(c(from_noneurope, from_euro_feeder, stepping_stone) ~ eng_post | to_team_id + season, nE, cluster = ~to_team_id),
       headers = c("direct from outside Europe", "via European non-big-5 club", "stepping stone"), digits = 3, fitstat = ~n)
cat("Two breaks: GBE (2021/22-2022/23) and ESC route (2023/24 on)\n")
nE[, `:=`(eng_gbe = as.integer(eng == 1 & season %in% 2021:2022), eng_esc = as.integer(eng == 1 & season >= 2023))]
fE <- feols(c(from_noneurope) ~ eng_gbe + eng_esc | to_team_id + season, nE, cluster = ~to_team_id)
print(coeftable(fE))
nE[, u21 := as.integer(age < 21)]
print(coeftable(feols(u21 ~ eng_gbe + eng_esc | to_team_id + season, nE, cluster = ~to_team_id)))
cat("Where the stepping stones were (England, post-2021):\n")
print(nE[eng == 1 & post == 1 & stepping_stone == 1, .N, by = from_comp][order(-N)][1:8])

## ---- (C) incidence: market values over time -------------------------------------------------
cat("\n== (C) Market-value panel (dcaribou valuations, last valuation per player-season)\n")
pv <- rdz(file.path(RAW, "dcaribou/player_valuations.csv.gz"),
          select = c("player_id", "date", "market_value_in_eur", "player_club_domestic_competition_id"))
setnames(pv, c("market_value_in_eur", "player_club_domestic_competition_id"), c("val", "comp"))
pv[, d := as.IDate(date)]
pv[, season := fifelse(month(d) >= 7L, year(d), year(d) - 1L)]
pv <- pv[season %between% c(2014L, 2025L) & season != 2020L & val > 0]
setorder(pv, player_id, season, d)
pv <- pv[pv[, .I[.N], by = .(player_id, season)]$V1]
prof <- rdz(file.path(RAW, "salimt/player_profiles.csv.gz"), select = c("player_id", "citizenship", "date_of_birth"))
pv <- merge(pv, prof, by = "player_id")
pv[, cits := strsplit(fifelse(is.na(citizenship), "", citizenship), "\\s{2,}")]
pv[, has_eu := vapply(cits, function(x) any(x %in% EU), TRUE)]
pv[, has_uk := vapply(cits, function(x) any(x %in% UK), TRUE)]
lc <- data.table(comp = names(LEAGUE_COUNTRY), ctry = LEAGUE_COUNTRY)
pv <- merge(pv, lc, by = "comp")
pv[, dom := mapply(function(x, y) any(x %in% y), cits, ctry)]
pv[, grp := fcase(dom, "domestic", has_eu, "eu", has_uk, "uk", default = "noneu")]
pv[, age := as.numeric(as.IDate(paste0(season, "-12-31")) - as.IDate(date_of_birth)) / 365.25]
pv[, `:=`(lval = log(val), post = as.integer(season >= 2021L))]
b5 <- pv[comp %in% BIG5 & grp %in% c("domestic", "eu", "noneu")]
b5[, eng_post := as.integer(comp == "GB1") * post]
cat("(C1) Big-5 player-season panel: value of each group in England after 2021 (player FE; domestic = base)\n")
m_c1 <- feols(lval ~ i(grp, eng_post, ref = "noneu") + age + I(age^2) | player_id + comp^season + grp^season,
              b5, cluster = ~player_id)
m_c1b <- feols(lval ~ i(grp, eng_post, ref = "noneu") + age + I(age^2) | player_id + comp^season + grp^season,
               b5[age < 25], cluster = ~player_id)
etable(m_c1, m_c1b, headers = c("all", "under 25"), keep = "eng_post", digits = 3, fitstat = ~n)
# exposure of each non-UK league to English demand: pre-2021 share of its outbound transfers going to UK leagues
tr <- rdz(file.path(CLEAN, "transfers_in.csv.gz"))
expo <- tr[date < as.IDate("2020-03-01") & from_comp %in% unlist(lapply(c(BIG5, SMALL, TIER2, "TR1"), identity)) &
             !from_comp %in% UK_LEAGUES,
           .(expo = mean(to_comp %in% UK_LEAGUES), n_out = .N), by = .(comp = from_comp)]
cat("\nPre-2021 share of each league's outbound moves (within the 22-league sample) going to UK leagues:\n")
print(expo[order(-expo)], digits = 2)
fl <- merge(pv[!comp %in% UK_LEAGUES], expo, by = "comp")
fl[, eu_any := as.integer(has_eu)]
fl[, eu_post_expo := eu_any * post * expo]
cat("\n(C2) Feeder-league incidence: EU-passport players' values after 2021, by league exposure to UK demand\n")
m_c2 <- feols(lval ~ eu_post_expo + age + I(age^2) | player_id + comp^season + eu_any^season,
              fl, cluster = ~comp)
m_c2o <- feols(lval ~ eu_post_expo + age + I(age^2) | player_id + comp^season + eu_any^season,
               fl[age >= 25], cluster = ~comp)
etable(m_c2, m_c2o, headers = c("all ages", "25+"), keep = "eu_post_expo", digits = 3, fitstat = ~n)
cat("Interpretation: coefficient x 0.10 = change in log value for EU players in a league sending 10% of its moves to the UK.\n")

## ---- (D) the mirror: UK players moving into EU leagues ---------------------------------------
cat("\n== (D) UK nationals signed by clubs in EU leagues, relative to EU-national foreign signings\n")
panel <- rdz(file.path(CLEAN, "panel_club_season_group.csv.gz"))
pm <- panel[!to_comp %in% UK_LEAGUES & group %in% c("eu", "uk") & season != 2020L]
pm[, post := as.integer(season >= 2021L)]
pm[, regime := fcase(to_comp == "NL1", "Netherlands (salary floor)",
                     to_comp %in% c("ES1", "IT1", "FR1", "ES2", "IT2", "FR2"), "Spain/Italy/France (non-EU caps)",
                     to_comp %in% c("L1", "L2"), "Germany (no cap)",
                     to_comp == "TR1", "Turkey (not EU)",
                     default = "other EU leagues")]
pm[, foreign_eu := as.integer(group == "uk") * post]
mir <- rbindlist(lapply(unique(pm$regime), function(r) {
  m <- fepois(n ~ foreign_eu | to_team_id^group + to_team_id^season, pm[regime == r], cluster = ~to_team_id)
  data.table(regime = r, est = coef(m)[[1]], se = se(m)[[1]],
             uk_pre = pm[regime == r & group == "uk" & post == 0, sum(n)],
             uk_post = pm[regime == r & group == "uk" & post == 1, sum(n)])
}))
print(mir, digits = 3)
cat("(Turkey was never in the single market for players: a placebo for the mirror.)\n")
sink()

## ---- figure: routing ---------------------------------------------------------------------------
rt <- nE[, .(share = mean(from_noneurope)), by = .(league = fifelse(eng == 1, "England", "Spain, Germany, Italy, France"),
                                                   season)][season != 2020L]
gr <- ggplot(rt, aes(season, share, colour = league)) +
  geom_vline(xintercept = 2020, linetype = "dashed", colour = COL[["ink2"]], linewidth = 0.3) +
  geom_line(aes(group = interaction(league, season > 2020)), linewidth = 0.7) + geom_point(size = 2) +
  geom_vline(xintercept = 2022.5, linetype = "dotted", colour = COL[["ink2"]], linewidth = 0.3) +
  annotate("text", x = c(2020.1, 2022.6), y = 0.385, label = c("GBE points system", "ESC route"),
           hjust = 0, size = 2.8, colour = COL[["ink2"]]) +
  scale_colour_manual(values = c("England" = COL[["eng"]], "Spain, Germany, Italy, France" = COL[["other"]])) +
  scale_y_continuous(labels = function(x) paste0(round(100 * x), "%"), limits = c(0, NA)) +
  scale_x_continuous(breaks = 2014:2025, labels = function(s) sprintf("%02d/%02d", s %% 100, (s + 1) %% 100)) +
  labs(x = NULL, y = "Share of non-EU signings bought\ndirectly from outside Europe",
       title = "More of England's non-EU signings now come straight from outside Europe",
       caption = "Non-EU signings to top-division clubs; 2020/21 omitted (COVID). Source: Transfermarkt.") +
  theme_paper
ggsave(file.path(FIG, "fig5_routing.png"), gr, width = 7, height = 3.6, dpi = 300, bg = "white")

## ---- (E) passport diversion: dual EU / non-EU nationals ---------------------------------------
sink(file.path(TAB, "08_extensions.txt"), append = TRUE, split = TRUE)
cat("\n== (E) Dual nationals: EU passport plus a non-European citizenship\n")
EUROPE_OTHER <- c("Serbia", "Bosnia-Herzegovina", "Montenegro", "North Macedonia", "Albania", "Kosovo",
                  "Ukraine", "Russia", "Belarus", "Moldova", "Georgia", "Armenia", "Azerbaijan", "Türkiye",
                  "Monaco", "Andorra", "San Marino", "Faroe Islands", "Israel", "Kazakhstan")
pr2 <- prof[, .(player_id, cits = strsplit(fifelse(is.na(citizenship), "", citizenship), "\\s{2,}"))]
pr2[, dual := vapply(cits, function(x) any(x %in% EU) && any(!(x %in% c(EU, UK, EUROPE_OTHER, "Ireland")) & x != ""), TRUE)]
fd <- t5[group %in% c("eu", "noneu")]
fd <- merge(fd, pr2[, .(player_id, dual)], by = "player_id", all.x = TRUE)
fd[, `:=`(is_dual = as.integer(dual), pure_eu = as.integer(group == "eu" & !dual))]
cat("Shares of foreign signings: dual EU/non-European nationals\n")
print(dcast(fd[, .(dual = round(mean(is_dual), 3)), by = .(league = fifelse(eng == 1, "England", "Other big-5"), post)],
            league ~ post, value.var = "dual"))
etable(feols(c(is_dual, pure_eu) ~ eng_post | to_team_id + season, fd, cluster = ~to_team_id),
       headers = c("dual national", "EU-only passport"), digits = 3, fitstat = ~n)
cat("Price of an EU passport for non-Europeans: log value of duals vs pure non-EU, England x post (record held fixed)\n")
fn <- fd[is_dual == 1 | group == "noneu"]
print(coeftable(feols(lmv ~ is_dual * eng_post + pre_eb + pre1 + age + I(age^2) | to_team_id + season + main_position,
                      fn, cluster = ~to_team_id))[c("is_dual", "is_dual:eng_post"), ])
sink()
