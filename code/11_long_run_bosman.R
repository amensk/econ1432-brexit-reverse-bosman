# 11_long_run_bosman.R
# Bosman forward, Brexit backward: the nationality mix of players who actually played in
# each big-5 league, 1992/93-2025/26 (stocks, from season appearance records).
# EU status is dated: a nationality counts as EU/EEA only from its accession (or EEA/Swiss
# agreement) date; British nationals count as EU in the other leagues until Dec 2020.
suppressMessages({library(data.table); library(fixest); library(ggplot2)})
ROOT <- path.expand("~/Documents/ECON1432_brexit_football")
RAW <- file.path(ROOT, "data/raw"); TAB <- file.path(ROOT, "output/tables"); FIG <- file.path(ROOT, "output/figures")
rdz <- function(p, ...) fread(cmd = paste("gzcat", shQuote(p)), ...)
src <- readLines(file.path(ROOT, "code/01_build_transfers.R"))
eval(parse(text = src[grep("^UK <-", src):(grep("^KEEP_LEAGUES", src))]))
sink(file.path(TAB, "11_long_run_bosman.txt"), split = TRUE)

# first season (season start year) in which each nationality had EU/EEA free movement in football
ACC <- c(setNames(rep(1958L, 6), c("Belgium", "France", "Germany", "Italy", "Luxembourg", "Netherlands")),
         Denmark = 1973L, Ireland = 1973L, Greece = 1981L, Spain = 1986L, Portugal = 1986L,
         Austria = 1994L, Finland = 1994L, Sweden = 1994L, Norway = 1994L, Iceland = 1994L,
         Liechtenstein = 1995L, Switzerland = 2002L,
         setNames(rep(2004L, 10), c("Cyprus", "Czech Republic", "Estonia", "Hungary", "Latvia", "Lithuania",
                                    "Malta", "Poland", "Slovakia", "Slovenia")),
         Bulgaria = 2007L, Romania = 2007L, Croatia = 2013L)
ACC <- c(ACC, setNames(rep(1958L, length(FR_OVERSEAS) + length(NL_OVERSEAS)), c(FR_OVERSEAS, NL_OVERSEAS)))

pp <- rdz(file.path(RAW, "salimt/player_performances.csv.gz"),
          select = c("player_id", "season_name", "competition_id", "team_id", "nb_on_pitch", "minutes_played"))
pp <- pp[competition_id %in% BIG5 & nb_on_pitch > 0]
yy <- as.integer(substr(pp$season_name, 1, 2)); pp[, season := fifelse(yy >= 50L, 1900L + yy, 2000L + yy)]
pp <- pp[season %between% c(1992L, 2024L)]   # 2025/26 was only a few rounds old at scrape time
pp <- pp[, .(apps = sum(nb_on_pitch), mins = sum(minutes_played, na.rm = TRUE)), by = .(player_id, season, comp = competition_id)]

pr <- rdz(file.path(RAW, "salimt/player_profiles.csv.gz"), select = c("player_id", "citizenship"))
pc <- pr[!is.na(citizenship) & citizenship != "",
         .(country = trimws(unlist(strsplit(citizenship, "\\s{2,}")))), by = player_id]
x <- merge(pp, pc, by = "player_id", allow.cartesian = TRUE)
dom <- data.table(comp = rep(names(LEAGUE_COUNTRY), lengths(LEAGUE_COUNTRY)), country = unlist(LEAGUE_COUNTRY))[comp %in% BIG5]
x[, `:=`(is_dom = paste(comp, country) %in% dom[, paste(comp, country)],
         is_uk  = country %in% UK,
         is_irl = country == "Ireland",
         acc    = ACC[country])]
x[, is_eu_t := !is.na(acc) & season >= acc]
# British nationals: EU in the other leagues up to 2019/20; the Jan 2021 cut falls mid 2020/21
x[comp != "GB1" & is_uk & season <= 2019L, is_eu_t := TRUE]
g <- x[, .(dom = any(is_dom), irl = any(is_irl), eu = any(is_eu_t)), by = .(player_id, season, comp, apps, mins)]
g[, grp := fcase(dom, "domestic", comp == "GB1" & irl, "irish", eu, "eu", default = "noneu")]

cat("Coverage: players with an appearance record per club-league-season (recent ~28-30)\n")
cov <- g[, .(players = .N), by = .(season, comp)][, .(players_per_league = round(mean(players))), by = season]
print(cov[season %in% c(1992, 1995, 1998, 2001, 2004, 2008, 2012, 2016, 2020, 2024)])

sh <- g[grp != "irish", .(foreign_sh = mean(grp != "domestic"),
                          eu_of_foreign = sum(grp == "eu") / sum(grp != "domestic"),
                          eu_of_foreign_apps = sum(apps[grp == "eu"]) / sum(apps[grp != "domestic"])),
        by = .(season, eng = fifelse(comp == "GB1", "England", "Other big-5"))]
setorder(sh, eng, season)
cat("\nForeign share of players and EU share of foreign players (head count and appearances)\n")
print(dcast(sh, season ~ eng, value.var = c("foreign_sh", "eu_of_foreign_apps")), digits = 3)
fwrite(sh, file.path(TAB, "11_long_run_shares.csv"))

# Bosman DiD-in-time: EU share of foreign appearances before vs after Dec 1995, all big-5
# (all five leagues were treated, so the comparison is before/after, with a 1992-95 trend check)
b <- sh[season %between% c(1992L, 2003L)]
b[, post_bosman := as.integer(season >= 1996L)]
cat("\n== Bosman: change in EU share of foreign appearances, 1992-95 vs 1996-2003 (season means)\n")
print(b[, .(eu_sh = round(mean(eu_of_foreign_apps), 3)), by = .(eng, post_bosman)])
cat("\n== Brexit: same measure, England vs other big-5, 2014-19 vs 2021-24\n")
r <- sh[season %between% c(2014L, 2024L) & season != 2020L]
r[, post := as.integer(season >= 2021L)]
print(dcast(r[, .(eu_sh = round(mean(eu_of_foreign_apps), 3)), by = .(eng, post)], eng ~ post, value.var = "eu_sh"))

# player-level LPM on the stock (appearance-weighted): EU among foreign players, England x post
fg <- g[grp %in% c("eu", "noneu") & season %between% c(2014L, 2024L) & season != 2020L]
fg[, `:=`(is_eu = as.integer(grp == "eu"), eng_post = as.integer(comp == "GB1" & season >= 2021L))]
cat("\n== Stock DiD (EU share of foreign players who appeared), league + season FE, weights = appearances\n")
etable(feols(is_eu ~ eng_post | comp + season, fg, cluster = ~comp),
       feols(is_eu ~ eng_post | comp + season, fg, weights = ~apps, cluster = ~comp),
       headers = c("players", "appearance-weighted"), digits = 3, fitstat = ~n,
       notes = "Five clusters only: read the s.e. as indicative.")

# figure: EU share of foreign appearances, England vs other big-5, 1992/93-2025/26
pal <- c("England" = "#2a78d6", "Other big-5" = "#eb6834")
sh[, seg := fifelse(season < 2020L, "a", "b")]
p <- ggplot(sh[season != 2020L], aes(season, eu_of_foreign_apps, colour = eng, group = interaction(eng, seg))) +
  annotate("rect", xmin = 1994.6, xmax = 1995.4, ymin = -Inf, ymax = Inf, fill = "#e6e5e0") +
  annotate("rect", xmin = 2019.6, xmax = 2020.4, ymin = -Inf, ymax = Inf, fill = "#e6e5e0") +
  annotate("text", x = 1995.6, y = 0.95, label = "Bosman ruling\n(Dec 1995)", hjust = 0, size = 3, colour = "#52514e") +
  annotate("text", x = 2019.4, y = 0.95, label = "Free movement ends\n(Jan 2021)", hjust = 1, size = 3, colour = "#52514e") +
  geom_line(linewidth = 0.8) + geom_point(size = 1.4) +
  scale_colour_manual(values = pal, name = NULL) +
  scale_y_continuous(labels = scales::percent, limits = c(0, 1)) +
  scale_x_continuous(breaks = seq(1992, 2024, 4), labels = function(s) paste0(s, "/", substr(s + 1, 3, 4))) +
  labs(title = "Bosman forward, Brexit backward",
       subtitle = "EU/EEA nationals' share of appearances by foreign players (EU status as it stood each season)",
       x = NULL, y = NULL, caption = "Source: Transfermarkt appearance records (salimt scrape). 2020/21 omitted. Coverage before 2000 is partial (England: only 6-10 foreign players a season with records in 1992/93-1994/95).") +
  theme_minimal(base_size = 10) +
  theme(legend.position = "top", panel.grid.minor = element_blank(), panel.grid.major = element_line(colour = "#e6e5e0"),
        plot.title = element_text(colour = "#0b0b0b", face = "bold"), plot.subtitle = element_text(colour = "#52514e"),
        plot.caption = element_text(colour = "#52514e", hjust = 0))
ggsave(file.path(FIG, "fig7_bosman_brexit_long_run.png"), p, width = 7, height = 4, dpi = 200)
# what drove England's 1994 jump? EU-group nationalities among foreign players, 1993 vs 1994
cat("\nForeign players with an appearance record, England, 1992-1999:\n")
print(g[comp == "GB1" & season <= 1999L & grp %in% c("eu", "noneu"), .N, by = season][order(season)])
cat("\nEngland, EU-status foreign players by nationality, 1993/94 vs 1994/95 (counts):\n")
print(dcast(x[comp == "GB1" & season %in% 1993:1994 & is_eu_t & !is_uk & !is_irl, .N, by = .(country, season)],
            country ~ season, value.var = "N", fill = 0)[order(-`1994`)][1:8])
sink()
