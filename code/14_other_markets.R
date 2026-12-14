# 14_other_markets.R
# Three other markets as comparisons for the English reform:
# (1) quota changes in the Saudi Pro League (loosened) and the Indian Super League (tightened),
#     from the scrape (10_scrape_tm_leagues.py) and the rule histories in notes/comparisons_research.md;
# (2) the Women's Super League, which came under the same GBE regime in Jan 2021
#     (Wikipedia list of foreign WSL players, coded by first WSL season);
# (3) Home Office sports visas by nationality (Vis_D02, 2005-2026 Q2), all sports.
suppressMessages({library(data.table); library(fixest); library(ggplot2)})
ROOT <- path.expand("~/Documents/ECON1432_brexit_football")
RAW <- file.path(ROOT, "data/raw"); TAB <- file.path(ROOT, "output/tables"); FIG <- file.path(ROOT, "output/figures")
src <- readLines(file.path(ROOT, "code/01_build_transfers.R"))
eval(parse(text = src[grep("^UK <-", src):(grep("^KEEP_LEAGUES", src))]))
sink(file.path(TAB, "14_other_markets.txt"), split = TRUE)

## ---- 1. quotas: Saudi Arabia and India -----------------------------------------------------------
# registered foreign-player cap per club (squad), by season start year; 2017 Saudi = 6, raised to 7 in Jan 2018
Q <- rbind(data.table(league = "SA1", season = 2014:2026,
                      quota = c(4, 4, 4, 6.5, 8, 7, 7, 7, 8, 8, 10, 10, 10)),
           data.table(league = "IND1", season = c(2014:2015, 2017:2026),
                      quota = c(8, 11, 8, 7, 7, 7, 6, 6, 6, 6, 6, 6)))
gs <- fread(file.path(TAB, "12_gulf_india_seasons.csv"))
q <- merge(Q, gs, by = c("league", "season"))
q[, pif := as.integer(league == "SA1" & season >= 2023L)]
cat("Foreign arrivals per club and the squad quota\n")
print(q[, .(league, season, quota, foreign_per_club, foreign_mv_m)])
cat("\n== Elasticity of foreign arrivals per club with respect to the quota (league FE; 2020/21 dropped)\n")
e1 <- feols(log(foreign_per_club) ~ log(quota) | league, q[season != 2020L], vcov = "hetero")
e2 <- feols(log(foreign_per_club) ~ log(quota) + pif | league, q[season != 2020L], vcov = "hetero")
e3 <- feols(log(foreign_mv_m) ~ log(quota) + pif | league, q[season != 2020L], vcov = "hetero")
etable(e1, e2, e3, headers = c("arrivals", "arrivals + PIF", "value of foreign arrivals"), digits = 3, fitstat = ~n)
cat("\nPeriod means of foreign arrivals per club:\n")
print(q[, .(per_club = round(mean(foreign_per_club), 1), quota = mean(quota)),
        by = .(league, era = fcase(league == "IND1" & season <= 2015L, "ISL 2014-15 (cap 8-11)",
                                   league == "IND1" & season <= 2020L, "ISL 2017-20 (cap 7-8)",
                                   league == "IND1", "ISL 2021-26 (cap 6)",
                                   season <= 2016L, "SPL 2014-16 (cap 4)",
                                   season <= 2022L, "SPL 2017-22 (cap 6.5-8)",
                                   default = "SPL 2023-26 (cap 8-10, PIF)"))])

## ---- 2. WSL ------------------------------------------------------------------------------------
w <- fread(file.path(RAW, "extra/wsl_foreign_players.csv"), encoding = "UTF-8")
# nation names on Wikipedia vs the EU list
w[nation == "Republic of Ireland", nation := "Ireland"]
w[, grp := fcase(nation == "Ireland", "irish", nation %in% EU, "eu", default = "noneu")]
w <- w[first %between% c(2014L, 2025L)]
cat("\nWSL: foreign players by first WSL season and group (season = start year; 2020 = 2020-21)\n")
ws <- dcast(w[, .N, by = .(first, grp)], first ~ grp, value.var = "N", fill = 0)
ws[, eu_share_of_foreign := round(eu / (eu + noneu), 3)]
print(ws)
cat("\nEU share of new non-Irish foreign WSL players: 2014-19 vs 2021-25 (2020-21 excluded)\n")
print(w[grp != "irish" & first != 2020L, .(eu_share = round(mean(grp == "eu"), 3), n = .N), by = .(post = first >= 2021L)])
cat("Two-sample test of the difference:\n")
tt <- w[grp != "irish" & first != 2020L]; tt[, `:=`(eu = as.integer(grp == "eu"), post = as.integer(first >= 2021L))]
print(coeftable(feols(eu ~ post, tt, vcov = "hetero")))
cat("\nWithin non-EU: the biggest sources, pre vs post\n")
print(dcast(w[grp == "noneu" & first != 2020L, .N, by = .(nation, post = fifelse(first >= 2021L, "post", "pre"))],
            nation ~ post, value.var = "N", fill = 0)[order(-post)][1:8])

## ---- 3. Home Office sports visas -------------------------------------------------------------------
v <- fread(file.path(RAW, "extra/homeoffice_sport_visas_visD02.csv"), encoding = "UTF-8")
v <- v[outcome == "Issued" & subgroup %in% c("Sportsperson (previously Tier 2)", "International Sportsperson")]
v[, year := as.integer(year)]
v[, grp := fifelse(nationality %in% c(EU27, "Iceland", "Liechtenstein", "Norway", "Switzerland"), "EU/EEA", "non-EU")]
vs <- dcast(v[year %between% c(2010L, 2025L), .(n = sum(decisions)), by = .(year, grp)], year ~ grp, value.var = "n", fill = 0)
cat("\nSportsperson (Tier 2) and International Sportsperson entry-clearance visas issued, all sports\n")
print(vs)
cat("Top EU/EEA nationalities, International Sportsperson, 2022-2025:\n")
print(v[grp == "EU/EEA" & year %between% c(2022L, 2025L), .(n = sum(decisions)), by = nationality][order(-n)][1:8])

## ---- figure: three kinds of barrier -----------------------------------------------------------------
gb <- fread(file.path(ROOT, "data/raw/tm_scrape/tm_league_moves.csv"), encoding = "UTF-8",
            select = c("league", "season", "club_id", "dir", "nat1", "nat2", "fee"))[league == "GB1"]
gb <- gb[dir == "in" & !grepl("End of loan", fee) & season %between% c(2014L, 2026L)]
gb[, g := fcase(nat1 %in% UK | nat2 %in% UK, "domestic", nat1 == "Ireland" | nat2 == "Ireland", "irish",
                nat1 %in% EU | nat2 %in% EU, "EU", default = "non-EU")]
nc <- gb[, .(clubs = uniqueN(club_id)), by = season]
pl <- merge(gb[g %in% c("EU", "non-EU"), .N, by = .(season, g)], nc, by = "season")
pl[, per_club := N / clubs][, panel := "Premier League: EU players need a permit from 2021"]
qq <- q[, .(season, per_club = foreign_per_club, g = "foreign", panel = fifelse(league == "SA1",
        "Saudi Pro League: quota loosened", "Indian Super League: quota tightened"))]
bars <- rbind(qq, pl[, .(season, per_club, g, panel)])
lines <- Q[, .(season, quota, panel = fifelse(league == "SA1", "Saudi Pro League: quota loosened", "Indian Super League: quota tightened"))]
lv <- c("Indian Super League: quota tightened", "Saudi Pro League: quota loosened", "Premier League: EU players need a permit from 2021")
bars[, panel := factor(panel, lv)]; lines[, panel := factor(panel, lv)]
p <- ggplot() +
  geom_col(data = bars[season != 2020L], aes(season, per_club, fill = g), width = 0.72) +
  geom_step(data = lines, aes(season - 0.5, quota), colour = "#0b0b0b", linewidth = 0.6, direction = "hv") +
  facet_wrap(~panel, nrow = 1) +
  scale_fill_manual(values = c(foreign = "#1baf7a", EU = "#2a78d6", "non-EU" = "#eb6834"), name = NULL,
                    breaks = c("foreign", "EU", "non-EU"), labels = c("Foreign arrivals", "EU arrivals", "Non-EU arrivals")) +
  scale_x_continuous(breaks = c(2014, 2020, 2026), labels = function(s) paste0(substr(s, 3, 4), "/", substr(s + 1, 3, 4))) +
  labs(title = "Quotas cut numbers; a nationality-neutral permit changes the mix",
       subtitle = "Arrivals per club and season (bars); black step = registered foreign-player cap per club",
       x = NULL, y = NULL,
       caption = "Source: Transfermarkt league transfer pages (scraped Nov 2026); quota histories from league and press sources. 2020/21 omitted; ISL 2016/17 missing.") +
  theme_minimal(base_size = 9) +
  theme(legend.position = "top", panel.grid.minor = element_blank(), panel.grid.major.x = element_blank(),
        panel.grid.major.y = element_line(colour = "#e6e5e0"), strip.text = element_text(face = "bold"),
        plot.title = element_text(colour = "#0b0b0b", face = "bold"), plot.subtitle = element_text(colour = "#52514e"),
        plot.caption = element_text(colour = "#52514e", hjust = 0))
ggsave(file.path(FIG, "fig8_quotas_vs_permit.png"), p, width = 8.5, height = 3.4, dpi = 200)
sink()
