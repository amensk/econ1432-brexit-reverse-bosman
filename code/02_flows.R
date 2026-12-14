# 02_flows.R
# H1/H2: did Brexit change how many EU and non-EU players English clubs sign?
# Descriptives, PPML triple-difference on club x season x group counts, event study,
# transfer-level composition, first robustness checks (big spenders, Scotland).
suppressMessages({library(data.table); library(fixest); library(ggplot2)})
ROOT  <- path.expand("~/Documents/ECON1432_brexit_football")
CLEAN <- file.path(ROOT, "data/clean")
FIG   <- file.path(ROOT, "output/figures")
TAB   <- file.path(ROOT, "output/tables")
rd <- function(f) fread(cmd = paste("gzcat", shQuote(file.path(CLEAN, f))))

BIG5  <- c("GB1", "ES1", "IT1", "L1", "FR1")
SMALL <- c("NL1", "BE1", "PO1", "A1", "C1", "DK1", "GR1", "TS1", "PL1", "KR1")
# Transfermarkt ids: Arsenal, Liverpool, Tottenham, Man City, Chelsea, Newcastle, Man Utd
BIG_SPENDERS <- c(11L, 31L, 148L, 281L, 631L, 762L, 985L)

## ---- figure style (validated palette: blue / orange / aqua) ----------------------
COL <- c(eng = "#2a78d6", other = "#eb6834", aqua = "#1baf7a",
         ink = "#0b0b0b", ink2 = "#52514e", grid = "#e6e5e0")
theme_paper <- theme_minimal(base_size = 10) +
  theme(panel.grid.minor = element_blank(), panel.grid.major.x = element_blank(),
        panel.grid.major.y = element_line(colour = COL[["grid"]], linewidth = 0.3),
        axis.text = element_text(colour = COL[["ink2"]]),
        axis.title = element_text(colour = COL[["ink2"]]),
        strip.text = element_text(colour = COL[["ink"]], face = "bold", hjust = 0),
        plot.title = element_text(colour = COL[["ink"]], face = "bold"),
        plot.subtitle = element_text(colour = COL[["ink2"]]),
        plot.caption = element_text(colour = COL[["ink2"]], hjust = 0, size = 7.5),
        legend.position = "top", legend.title = element_blank())
season_lab <- function(s) sprintf("%02d/%02d", s %% 100, (s + 1) %% 100)

tr    <- rd("transfers_in.csv.gz")
panel <- rd("panel_club_season_group.csv.gz")
sink(file.path(TAB, "02_flows_results.txt"), split = TRUE)

## ---- 1. descriptives -------------------------------------------------------------
p5 <- panel[to_comp %in% BIG5 & season != 2020L & group %in% c("domestic", "eu", "noneu")]
p5[, `:=`(eng = as.integer(to_comp == "GB1"), post = as.integer(season >= 2021L))]
p5[, eng_post := eng * post]

desc <- p5[season != 2025L,
           .(signings_per_club = mean(n)),
           by = .(league = fifelse(eng == 1, "England", "Other big-5"),
                  period = fifelse(post == 1, "post 21/22-24/25", "pre 14/15-19/20"), group)]
cat("\n== Mean signings per club-season (full seasons only; COVID season 20/21 dropped)\n")
print(dcast(desc, league + period ~ group, value.var = "signings_per_club"), digits = 3)

fig1 <- p5[, .(y = mean(n)), by = .(season, group,
                                    league = fifelse(eng == 1, "England (Premier League)",
                                                     "Spain, Germany, Italy, France"))]
fig1[, group := factor(group, c("eu", "noneu", "domestic"),
                       c("EU/EEA/Swiss passport", "Non-EU", "Domestic"))]
g1 <- ggplot(fig1, aes(season, y, colour = league)) +
  annotate("rect", xmin = 2019.5, xmax = 2020.5, ymin = -Inf, ymax = Inf, fill = "#f1f0ec") +
  geom_vline(xintercept = 2020.5, linetype = "dashed", colour = COL[["ink2"]], linewidth = 0.3) +
  geom_line(linewidth = 0.7) + geom_point(size = 1.6) +
  facet_wrap(~group, nrow = 1) +
  scale_colour_manual(values = c(COL[["eng"]], COL[["other"]])) +
  scale_x_continuous(breaks = seq(2014, 2025, 2), labels = season_lab) +
  labs(x = NULL, y = "Signings per club per season",
       title = "Incoming signings by nationality group",
       subtitle = "Top-division clubs; transfers and loans. Dashed line: GBE rules apply from 1 Jan 2021.",
       caption = "Shaded: 2020/21 dropped (COVID windows). 2025/26 = summer window only. Source: Transfermarkt via salimt/football-datasets.") +
  theme_paper
ggsave(file.path(FIG, "fig1_signings_by_group.png"), g1, width = 8, height = 3.4, dpi = 300, bg = "white")

## ---- 2. PPML triple-difference -------------------------------------------------------
cat("\n== PPML: club x season x group counts, big-5 (domestic = base group)\n")
m_ddd  <- fepois(n ~ i(group, eng_post, ref = "domestic") |
                   to_team_id^group + season^group + to_team_id^season,
                 data = p5, cluster = ~to_team_id)
m_ddd_perm <- fepois(n_perm ~ i(group, eng_post, ref = "domestic") |
                       to_team_id^group + season^group + to_team_id^season,
                     data = p5, cluster = ~to_team_id)
m_ddd_nobig <- fepois(n ~ i(group, eng_post, ref = "domestic") |
                        to_team_id^group + season^group + to_team_id^season,
                      data = p5[!to_team_id %in% BIG_SPENDERS], cluster = ~to_team_id)
# separate DiDs: the two Viner effects in levels
m_eu  <- fepois(n ~ eng_post | to_team_id + season, data = p5[group == "eu"], cluster = ~to_team_id)
m_ne  <- fepois(n ~ eng_post | to_team_id + season, data = p5[group == "noneu"], cluster = ~to_team_id)
m_dom <- fepois(n ~ eng_post | to_team_id + season, data = p5[group == "domestic"], cluster = ~to_team_id)
etable(m_ddd, m_ddd_perm, m_ddd_nobig, m_eu, m_ne, m_dom,
       headers = c("DDD all", "DDD permanent", "DDD no big-7", "EU only", "Non-EU only", "Domestic only"),
       digits = 3, fitstat = ~n)
pct <- function(b) sprintf("%+.0f%%", 100 * (exp(b) - 1))
cat("\nImplied % changes, DDD all: EU", pct(coef(m_ddd)[1]), "| non-EU", pct(coef(m_ddd)[2]), "\n")
cat("Separate DiDs: EU", pct(coef(m_eu)), "| non-EU", pct(coef(m_ne)), "| domestic", pct(coef(m_dom)), "\n")

## ---- 3. event study (reference season 2019/20) ----------------------------------
p5[, `:=`(eng_eu = as.integer(eng == 1 & group == "eu"),
          eng_ne = as.integer(eng == 1 & group == "noneu"))]
m_es <- fepois(n ~ i(season, eng_eu, ref = 2019) + i(season, eng_ne, ref = 2019) |
                 to_team_id^group + season^group + to_team_id^season,
               data = p5, cluster = ~to_team_id)
ct <- as.data.table(coeftable(m_es), keep.rownames = "term")
setnames(ct, c("term", "est", "se", "z", "p"))
ct[, season := as.integer(sub("^season::(\\d{4}):.*$", "\\1", term))]
ct[, series := fifelse(grepl("eng_eu", term), "EU signings", "Non-EU signings")]
ct <- rbind(ct, data.table(term = "ref", est = 0, se = 0, z = NA, p = NA, season = 2019L,
                           series = c("EU signings", "Non-EU signings")), fill = TRUE)
cat("\n== Event study coefficients (log points, relative to 2019/20; England x group)\n")
print(dcast(ct, season ~ series, value.var = "est"), digits = 2)
dodge <- position_dodge(width = 0.35)
g2 <- ggplot(ct, aes(season, est, colour = series)) +
  geom_hline(yintercept = 0, colour = COL[["ink2"]], linewidth = 0.3) +
  geom_vline(xintercept = 2020, linetype = "dashed", colour = COL[["ink2"]], linewidth = 0.3) +
  geom_errorbar(aes(ymin = est - 1.96 * se, ymax = est + 1.96 * se), width = 0, linewidth = 0.5, position = dodge) +
  geom_point(size = 1.9, position = dodge) +
  scale_colour_manual(values = c(COL[["eng"]], COL[["other"]])) +
  scale_x_continuous(breaks = 2014:2025, labels = season_lab) +
  labs(x = NULL, y = "Log points vs 2019/20 (relative to domestic signings)",
       title = "Event study: English clubs' signings by group, relative to the other big-5",
       subtitle = "PPML with club x group, season x group and club x season fixed effects; 95% CIs clustered by club.",
       caption = "2020/21 omitted (COVID). Dashed line: GBE rules from 1 Jan 2021 (first full post window: summer 2021).") +
  theme_paper
ggsave(file.path(FIG, "fig2_event_study_flows.png"), g2, width = 8, height = 3.6, dpi = 300, bg = "white")

## ---- 4. composition at the transfer level -------------------------------------------
t5 <- tr[to_comp %in% BIG5 & covid == FALSE & group %in% c("domestic", "eu", "noneu")]
t5[, `:=`(eng = as.integer(to_comp == "GB1"), post = as.integer(date >= as.IDate("2021-01-01")))]
t5[, eng_post := eng * post]
t5[, `:=`(u21 = as.integer(age < 21), lmv = log(mv), lfee = log(fee),
          sell_big5 = as.integer(sell_band == "big5_top"),
          sell_lower = as.integer(sell_band %in% c("lower_div", "youth_or_unknown")))]
cat("\n== Share EU among foreign signings (LPM), big-5\n")
m_share <- feols(as.integer(group == "eu") ~ eng_post | to_team_id + season,
                 data = t5[group != "domestic"], cluster = ~to_team_id)
print(coeftable(m_share))
cat("\n== Who gets signed: triple-difference at the transfer level (domestic = base)\n")
fe_ddd <- "| to_comp^season + group^season + to_comp^group + to_team_id"
outs <- c("age", "u21", "sell_big5", "sell_lower", "lmv", "lfee")
ms <- lapply(outs, function(y) feols(as.formula(paste(y, "~ i(group, eng_post, ref = 'domestic')", fe_ddd)),
                                     data = t5, cluster = ~to_team_id))
etable(ms, headers = outs, digits = 3, fitstat = ~n)

## ---- 5. Scotland: same rules, none of the Premier League money ------------------------
ps <- panel[to_comp %in% c("SC1", SMALL) & season != 2020L & group %in% c("domestic", "eu", "noneu")]
ps[, sco_post := as.integer(to_comp == "SC1" & season >= 2021L)]
cat("\n== Scotland vs other small European leagues (PPML DDD)\n")
m_sco <- fepois(n ~ i(group, sco_post, ref = "domestic") |
                  to_team_id^group + season^group + to_team_id^season,
                data = ps, cluster = ~to_team_id)
m_sco_eu <- fepois(n ~ sco_post | to_team_id + season, data = ps[group == "eu"], cluster = ~to_team_id)
m_sco_ne <- fepois(n ~ sco_post | to_team_id + season, data = ps[group == "noneu"], cluster = ~to_team_id)
etable(m_sco, m_sco_eu, m_sco_ne, headers = c("DDD", "EU only", "Non-EU only"), digits = 3, fitstat = ~n)

## ---- 6. Irish placebo (within England: Irish vs domestic) ---------------------------
pi <- panel[to_comp == "GB1" & season != 2020L & group %in% c("domestic", "irish")]
pi[, irish_post := as.integer(group == "irish" & season >= 2021L)]
cat("\n== Irish placebo: Irish vs domestic signings by English clubs, post vs pre\n")
cat("Irish signings by season:\n"); print(pi[group == "irish", .(n = sum(n)), by = season][order(season)])
m_irl <- fepois(n ~ irish_post | to_team_id^group + to_team_id^season, data = pi, cluster = ~to_team_id)
print(coeftable(m_irl))
sink()
