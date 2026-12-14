# 12_tm_scrape_analysis.R
# Uses the fresh Transfermarkt league scrape (10_scrape_tm_leagues.py), 2012/13-2026/27:
# (1) validate against the salimt data and re-estimate the headline on an independent source,
#     now including 2025/26 and the 2026/27 summer;
# (2) the 2026/27 ESC age limit (players born on or after 1 Jan 2003);
# (3) the Gulf and Indian leagues: foreign quotas, the 2023 Saudi shock, and whether Saudi
#     demand for veterans could explain England's fall in EU signings aged 25+.
suppressMessages({library(data.table); library(fixest); library(ggplot2)})
ROOT <- path.expand("~/Documents/ECON1432_brexit_football")
RAW <- file.path(ROOT, "data/raw"); CLEAN <- file.path(ROOT, "data/clean")
TAB <- file.path(ROOT, "output/tables"); FIG <- file.path(ROOT, "output/figures")
src <- readLines(file.path(ROOT, "code/01_build_transfers.R"))
eval(parse(text = src[grep("^UK <-", src):(grep("^KEEP_LEAGUES", src))]))
sink(file.path(TAB, "12_tm_scrape.txt"), split = TRUE)

m <- fread(file.path(RAW, "tm_scrape/tm_league_moves.csv"), encoding = "UTF-8", colClasses = list(character = c("age", "fee", "mv")))
m <- unique(m, by = c("league", "season", "club_id", "dir", "player_id", "other_club_id"))
money <- function(x) {
  v <- suppressWarnings(as.numeric(gsub("[^0-9.]", "", x)))
  v * fifelse(grepl("bn", x), 1e9, fifelse(grepl("m", x, ignore.case = TRUE), 1e6, fifelse(grepl("k", x, ignore.case = TRUE), 1e3, NA_real_)))
}
m[, `:=`(age = suppressWarnings(as.numeric(age)), mv_eur = money(mv),
         loan_return = grepl("End of loan", fee), loan = grepl("loan", fee, ignore.case = TRUE) & !grepl("End of loan", fee))]
GULF_DOM <- list(SA1 = "Saudi Arabia", UAE1 = "United Arab Emirates", IND1 = "India", QSL = "Qatar")
LC <- c(LEAGUE_COUNTRY, GULF_DOM, list(GB3 = UK, GB4 = UK, L3 = "Germany", FR3 = c("France", FR_OVERSEAS)))
UK_LEAGUES <- c(UK_LEAGUES, "GB3", "GB4")
m[, is_dom := mapply(function(l, a, b) any(c(a, b) %in% LC[[l]]), league, nat1, nat2)]
m[, any_eu := nat1 %in% EU | nat2 %in% EU]
m[, any_uk := nat1 %in% UK | nat2 %in% UK]
m[, any_irl := nat1 == "Ireland" | nat2 == "Ireland"]
m[, group := fcase(is_dom, "domestic",
                   league %in% UK_LEAGUES & any_irl, "irish",
                   any_eu, "eu",
                   any_uk, "uk",
                   default = "noneu")]
ins <- m[dir == "in" & !loan_return]
cat("Scraped arrivals (excl. loan returns) by league:\n"); print(ins[, .N, by = league][order(-N)])

## ---- 1. validation and replication ------------------------------------------------------------
tr <- fread(cmd = paste("gzcat", shQuote(file.path(CLEAN, "transfers_in.csv.gz"))),
            select = c("to_team_id", "season", "to_comp", "group", "covid"))
a <- tr[to_comp %in% BIG5, .(n_salimt = .N), by = .(club_id = to_team_id, season, group)]
b <- ins[league %in% BIG5, .(n_scrape = .N), by = .(club_id, season, group)]
v <- merge(a, b, by = c("club_id", "season", "group"), all = TRUE)[season %between% c(2014L, 2024L)]
v[is.na(n_salimt), n_salimt := 0]; v[is.na(n_scrape), n_scrape := 0]
cat(sprintf("\nValidation, club x season x group counts 2014-2024: corr = %.3f, totals salimt %d vs scrape %d\n",
            v[, cor(n_salimt, n_scrape)], v[, sum(n_salimt)], v[, sum(n_scrape)]))

f <- ins[league %in% BIG5 & group %in% c("eu", "noneu") & season %between% c(2014L, 2026L) & season != 2020L]
f[, `:=`(is_eu = as.integer(group == "eu"), eng = as.integer(league == "GB1"))]
f[, eng_post := eng * as.integer(season >= 2021L)]
cat("\n== Headline on the independent scrape: EU share of foreign arrivals, LPM, club + season FE\n")
r1 <- feols(is_eu ~ eng_post | club_id + season, f[season <= 2024L], cluster = ~club_id)
r2 <- feols(is_eu ~ eng_post | club_id + season, f, cluster = ~club_id)
r3 <- feols(is_eu ~ eng_post | club_id + season, f[season <= 2022L], cluster = ~club_id)
etable(r1, r2, r3, headers = c("2014-24 (as paper)", "2014-26/27", "2014-22 (pre-Saudi boom)"), digits = 3, fitstat = ~n)
cat("\nEvent study (England x season, ref 2019/20), 2014-2026:\n")
es <- feols(is_eu ~ i(season, eng, ref = 2019L) | club_id + season, f, cluster = ~club_id)
ct <- as.data.table(coeftable(es), keep.rownames = "term"); ct[, season := as.integer(gsub("\\D", "", sub(":eng", "", term)))]
print(ct[, .(season, est = round(Estimate, 3), se = round(`Std. Error`, 3))])
fwrite(ct[, .(season, est = Estimate, se = `Std. Error`)], file.path(TAB, "12_event_study_scrape.csv"))

## ---- 2. ESC age limit from 2026/27 (born on/after 1 Jan 2003: age <= 23 at the summer 2026 window)
cat("\n== Non-EU arrivals aged 23 or under (share of non-EU arrivals), England vs other big-5\n")
nu <- ins[league %in% BIG5 & group == "noneu" & !is.na(age) & season %between% c(2014L, 2026L) & season != 2020L]
nu[, `:=`(u23 = as.integer(age <= 23), eng = as.integer(league == "GB1"))]
print(dcast(nu[, .(u23 = round(mean(u23), 3), n = .N), by = .(season, eng = fifelse(eng == 1, "England", "Other"))],
            season ~ eng, value.var = c("u23", "n")))
nu[, period := fcase(season <= 2019L, "pre", season <= 2022L, "gbe", season <= 2025L, "esc", default = "esc_u23")]
cat("U23 share DiD by regime (ref = pre), club + season FE:\n")
print(coeftable(feols(u23 ~ i(period, eng, ref = "pre") | club_id + season, nu, cluster = ~club_id)))

## ---- 3. Gulf and Indian leagues --------------------------------------------------------------
g <- ins[league %in% names(GULF_DOM) & season %between% c(2012L, 2026L)]
g[, foreign := !is_dom]
g[, origin := fcase(other_country %in% c("England"), "England",
                    other_country %in% c("Spain", "Italy", "Germany", "France"), "ES/IT/DE/FR",
                    other_country %in% c(EU, UK, "Türkiye", "Turkey", "Russia", "Ukraine", "Serbia"), "Other Europe",
                    other_country == LC[league], "Same league country",
                    default = "Rest of world")]
nclub <- m[league %in% names(GULF_DOM), .(clubs = uniqueN(club_id)), by = .(league, season)]
gs <- g[, .(foreign_in = sum(foreign), all_in = .N,
            foreign_mv_m = round(sum(mv_eur[foreign], na.rm = TRUE) / 1e6),
            foreign_from_big5 = sum(foreign & origin %in% c("England", "ES/IT/DE/FR")),
            foreign_eu = sum(foreign & group == "eu"),
            med_age_foreign = median(age[foreign], na.rm = TRUE)), by = .(league, season)]
gs <- merge(gs, nclub, by = c("league", "season"))
gs[, foreign_per_club := round(foreign_in / clubs, 1)]
cat("\nForeign arrivals in the Gulf and Indian leagues by season\n")
print(gs[order(league, season)])
fwrite(gs, file.path(TAB, "12_gulf_india_seasons.csv"))

# Moves out of the big-5 to the Gulf: by origin country and the player's nationality group there
out5 <- m[league %in% BIG5 & dir == "out" & !loan_return & other_country %in% c("Saudi Arabia", "United Arab Emirates", "Qatar")]
cat("\nDepartures from big-5 clubs to Saudi/UAE/Qatar clubs, by season and selling league\n")
print(dcast(out5[season %between% c(2014L, 2026L), .N, by = .(season, league)], season ~ league, value.var = "N", fill = 0))
cat("Of which aged 25+ with an EU passport (the group England stopped buying):\n")
print(dcast(out5[season %between% c(2014L, 2026L) & age >= 25 & any_eu, .N, by = .(season, league)], season ~ league, value.var = "N", fill = 0))
# exposure: Gulf departures per club-season, England vs others, pre vs post-2023
nc5 <- m[league %in% BIG5, .(clubs = uniqueN(club_id)), by = .(league, season)]
ex <- merge(out5[, .N, by = .(league, season)], nc5, by = c("league", "season"), all.y = TRUE)
ex[is.na(N), N := 0]
cat("Departures to the Gulf per club, 2014-22 vs 2023-26:\n")
print(dcast(ex[season %between% c(2014L, 2026L), .(per_club = round(sum(N) / sum(clubs), 2)),
               by = .(league, era = fifelse(season >= 2023L, "2023-26", "2014-22"))], league ~ era, value.var = "per_club"))

# EU 25+ arrivals in England: does the fall survive dropping the Saudi-boom seasons?
cat("\n== PPML on club-season counts of EU arrivals aged 25+, England x post, by sample window\n")
cnt <- ins[league %in% BIG5 & season %between% c(2014L, 2026L) & season != 2020L & group %in% c("domestic", "eu", "noneu")]
cnt[, old := as.integer(!is.na(age) & age >= 25)]
cs <- unique(m[league %in% BIG5 & season %between% c(2014L, 2026L), .(club_id, season, league)])
gr <- CJ(club_id = unique(cs$club_id), season = unique(cs$season), group = c("domestic", "eu", "noneu"))
gr <- merge(gr, cs, by = c("club_id", "season"))
gr <- merge(gr, cnt[old == 1, .N, by = .(club_id, season, group)], by = c("club_id", "season", "group"), all.x = TRUE)
gr[is.na(N), N := 0][, eng_post := as.integer(league == "GB1" & season >= 2021L)]
pp <- lapply(list(c(2014L, 2022L), c(2014L, 2024L), c(2014L, 2026L)), function(w)
  fepois(N ~ i(group, eng_post, ref = "domestic") | club_id^group + season^group + club_id^season,
         gr[season %between% w & season != 2020L], cluster = ~club_id))
etable(pp, headers = c("to 2022/23", "to 2024/25", "to 2026/27"), digits = 3, fitstat = ~n)

## ---- 4. the money gradient: League One and Two vs Germany's 3. Liga and France's National ----
cat("\n== Third and fourth tiers: EU share of foreign arrivals, England (GB3, GB4) vs L3 and FR3\n")
lt <- ins[league %in% c("GB3", "GB4", "L3", "FR3") & group %in% c("eu", "noneu") & season %between% c(2014L, 2026L) & season != 2020L]
lt[, `:=`(is_eu = as.integer(group == "eu"), eng_post = as.integer(league %in% c("GB3", "GB4") & season >= 2021L))]
print(dcast(lt[, .(eu_sh = round(mean(is_eu), 3), n = .N), by = .(eng = league %in% c("GB3", "GB4"), post = season >= 2021L)],
            eng ~ post, value.var = c("eu_sh", "n")))
etable(feols(is_eu ~ eng_post | club_id + season, lt, cluster = ~club_id),
       feols(is_eu ~ eng_post | club_id + season, lt[season <= 2024L], cluster = ~club_id),
       headers = c("2014-26/27", "2014-24/25"), digits = 3, fitstat = ~n)
cat("Foreign arrivals per club-season by group, English third/fourth tiers:\n")
nc <- m[league %in% c("GB3", "GB4"), .(clubs = uniqueN(club_id)), by = season]
print(merge(dcast(lt[league %in% c("GB3", "GB4"), .N, by = .(season, group)], season ~ group, value.var = "N", fill = 0), nc)[
  , .(season, eu_per_club = round(eu / clubs, 2), noneu_per_club = round(noneu / clubs, 2))])

## ---- figure: Gulf and Indian foreign arrivals per club --------------------------------------
lab <- c(SA1 = "Saudi Pro League", UAE1 = "UAE Pro League", QSL = "Qatar Stars League", IND1 = "Indian Super League")
gs[, league_name := factor(lab[league], levels = lab)]
p <- ggplot(gs[season %between% c(2014L, 2026L) & !(league == "IND1" & season < 2014L)],
            aes(season, foreign_per_club)) +
  geom_col(fill = "#1baf7a", width = 0.7) +
  facet_wrap(~league_name, nrow = 1) +
  scale_x_continuous(breaks = c(2014, 2020, 2026), labels = function(s) paste0(substr(s, 3, 4), "/", substr(s + 1, 3, 4))) +
  labs(title = "Foreign arrivals per club, Gulf and Indian leagues",
       subtitle = "Signings and loans in, excluding loan returns; season = summer window plus the following winter",
       x = NULL, y = NULL, caption = "Source: Transfermarkt league transfer pages, scraped Nov 2026. 2026/27 = summer window only.") +
  theme_minimal(base_size = 9) +
  theme(panel.grid.minor = element_blank(), panel.grid.major.x = element_blank(), panel.grid.major.y = element_line(colour = "#e6e5e0"),
        plot.title = element_text(colour = "#0b0b0b", face = "bold"), plot.subtitle = element_text(colour = "#52514e"),
        plot.caption = element_text(colour = "#52514e", hjust = 0), strip.text = element_text(face = "bold"))
ggsave(file.path(FIG, "fig8_gulf_india_foreign.png"), p, width = 8, height = 3.2, dpi = 200)
sink()
