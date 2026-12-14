# 05_money_checks.R
# Rules or money? (Kotz, 28 Oct). Headline composition event study, superstar split,
# promotion test, Championship vs other second tiers, robustness, placebo-league inference.
suppressMessages({library(data.table); library(fixest); library(ggplot2)})
ROOT  <- path.expand("~/Documents/ECON1432_brexit_football")
CLEAN <- file.path(ROOT, "data/clean")
FIG   <- file.path(ROOT, "output/figures"); TAB <- file.path(ROOT, "output/tables")
rdz <- function(p) fread(cmd = paste("gzcat", shQuote(p)))
BIG5  <- c("GB1", "ES1", "IT1", "L1", "FR1")
POOL  <- c("ES1", "IT1", "L1", "FR1", "NL1", "BE1", "PO1", "A1", "C1", "DK1", "GR1", "TS1", "PL1", "KR1", "TR1")
TIER2 <- c("GB2", "ES2", "IT2", "L2", "FR2")
BIG_SPENDERS <- c(11L, 31L, 148L, 281L, 631L, 762L, 985L)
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
season_lab <- function(s) sprintf("%02d/%02d", s %% 100, (s + 1) %% 100)
sink(file.path(TAB, "05_money_checks.txt"), split = TRUE)

tr    <- rdz(file.path(CLEAN, "transfers_in.csv.gz"))
panel <- rdz(file.path(CLEAN, "panel_club_season_group.csv.gz"))
tr[, post := as.integer(date >= as.IDate("2021-01-01"))]
foreign <- tr[group %in% c("eu", "noneu")]
foreign[, is_eu := as.integer(group == "eu")]

## ---- (a) headline: EU share of foreign signings, England minus other big-5, by season -----
f5 <- foreign[to_comp %in% BIG5 & covid == FALSE]
f5[, eng := as.integer(to_comp == "GB1")]
m_es <- feols(is_eu ~ i(season, eng, ref = 2019) | to_team_id + season, data = f5, cluster = ~to_team_id)
b <- coef(m_es); V <- vcov(m_es)
yrs <- as.integer(sub("^season::(\\d{4}):.*$", "\\1", names(b)))
all_yrs <- sort(c(yrs, 2019L)); pre <- all_yrs[all_yrs <= 2019L]
es <- rbindlist(lapply(all_yrs, function(y) {
  a <- setNames(rep(0, length(b)), names(b))
  if (y != 2019L) a[yrs == y] <- 1
  a[yrs %in% pre] <- a[yrs %in% pre] - 1 / length(pre)
  data.table(season = y, est = sum(a * b), se = sqrt(drop(t(a) %*% V %*% a)))
}))
cat("== (a) EU share of foreign signings: England minus other big-5, re-based to pre-2020 mean\n")
print(es, digits = 2)
raw <- f5[, .(eu_share = mean(is_eu)), by = .(season, eng)]
cat("\nRaw EU share of foreign signings:\n"); print(dcast(raw, season ~ eng, value.var = "eu_share"), digits = 2)
g <- ggplot(es, aes(season, est)) +
  geom_hline(yintercept = 0, colour = COL[["ink2"]], linewidth = 0.3) +
  geom_vline(xintercept = 2020, linetype = "dashed", colour = COL[["ink2"]], linewidth = 0.3) +
  geom_errorbar(aes(ymin = est - 1.96 * se, ymax = est + 1.96 * se), width = 0, linewidth = 0.5, colour = COL[["eng"]]) +
  geom_point(size = 2, colour = COL[["eng"]]) +
  scale_y_continuous(labels = function(x) paste0(round(100 * x), " pp")) +
  scale_x_continuous(breaks = 2014:2025, labels = season_lab) +
  labs(x = NULL, y = "EU share of foreign signings\n(England minus other big-5)",
       title = "After 2021, English clubs' foreign signings tilted away from EU passport holders",
       subtitle = "Linear probability event study; club and season fixed effects; 95% CIs clustered by club; pre-2020 average = 0.",
       caption = "Foreign = EU/EEA/Swiss or non-EU passport, excluding domestic players. 2020/21 omitted (COVID). 2025/26 = summer window only.") +
  theme_paper
ggsave(file.path(FIG, "fig4_eu_share_event_study.png"), g, width = 8, height = 3.6, dpi = 300, bg = "white")

## ---- (b) robustness of the composition shift --------------------------------------------
f5[, eng_post := eng * post]
r1 <- feols(is_eu ~ eng_post | to_team_id + season, data = f5, cluster = ~to_team_id)
r2 <- feols(is_eu ~ eng_post | to_team_id + season, data = f5[!to_team_id %in% BIG_SPENDERS], cluster = ~to_team_id)
r3 <- feols(is_eu ~ eng_post | to_team_id + season, data = f5[loan == FALSE], cluster = ~to_team_id)
fc <- foreign[to_comp %in% BIG5]; fc[, eng_post := as.integer(to_comp == "GB1") * post]
r4 <- feols(is_eu ~ eng_post | to_team_id + season, data = fc, cluster = ~to_team_id)              # COVID windows kept
r5 <- feols(is_eu ~ eng_post | to_team_id + season, data = f5[cro_transition == FALSE], cluster = ~to_team_id)
r6 <- feols(is_eu ~ eng_post + age + I(age^2) | to_team_id + season + main_position + sell_band, data = f5, cluster = ~to_team_id)
cat("\n== (b) Composition shift: robustness\n")
etable(r1, r2, r3, r4, r5, r6, headers = c("main", "no big-7", "permanent only", "COVID kept", "Croatia flag", "+ age, position, selling band"),
       digits = 3, fitstat = ~n)

## ---- (c) superstar split: top decile of market value vs the rest ----------------------------
t5 <- tr[to_comp %in% BIG5 & covid == FALSE & group %in% c("domestic", "eu", "noneu") & !is.na(mv)]
t5[, top10 := mv >= quantile(mv, 0.9), by = season]
cnt <- t5[, .N, by = .(to_team_id, season, group, seg = fifelse(top10, "top 10% by value", "rest"))]
grid <- unique(panel[to_comp %in% BIG5 & season != 2020L, .(to_team_id, season, to_comp)])
grid <- grid[, .(group = rep(c("domestic", "eu", "noneu"), 2), seg = rep(c("top 10% by value", "rest"), each = 3)),
             by = .(to_team_id, season, to_comp)]
grid <- merge(grid, cnt, by = c("to_team_id", "season", "group", "seg"), all.x = TRUE)
grid[is.na(N), N := 0L]
grid[, eng_post := as.integer(to_comp == "GB1" & season >= 2021L)]
cat("\n== (c) Superstar split: PPML DDD by market-value segment (domestic = base)\n")
for (s in c("top 10% by value", "rest")) {
  m <- fepois(N ~ i(group, eng_post, ref = "domestic") | to_team_id^group + season^group + to_team_id^season,
              data = grid[seg == s], cluster = ~to_team_id)
  cat(s, ":\n"); print(round(coeftable(m)[, 1:2], 3))
}

## ---- (d) promotion test: does Premier League money change the mix? (pre-2021 only) --------
pe <- foreign[to_comp %in% c("GB1", "GB2") & season <= 2019L]
movers <- pe[, .(n_div = uniqueN(to_comp)), by = to_team_id][n_div == 2, to_team_id]
pe[, in_pl := as.integer(to_comp == "GB1")]
m_pro  <- feols(is_eu ~ in_pl | to_team_id + season, data = pe, cluster = ~to_team_id)
m_pro2 <- feols(is_eu ~ in_pl | to_team_id + season, data = pe[to_team_id %in% movers], cluster = ~to_team_id)
pp <- panel[to_comp %in% c("GB1", "GB2") & season <= 2019L & group %in% c("domestic", "eu", "noneu")]
pp[, in_pl := as.integer(to_comp == "GB1")]
m_pro3 <- fepois(n ~ i(group, in_pl, ref = "domestic") | to_team_id^group + season^group + to_team_id^season,
                 data = pp, cluster = ~to_team_id)
cat("\n== (d) Promotion test, 2014/15-2019/20, English clubs in PL or Championship\n")
cat("clubs observed in both divisions:", length(movers), "\n")
etable(m_pro, m_pro2, headers = c("EU share, all", "EU share, movers"), digits = 3, fitstat = ~n)
cat("PPML DDD: effect of being in the PL on group counts (domestic = base)\n"); print(round(coeftable(m_pro3)[, 1:2], 3))

## ---- (e) Championship vs other second tiers (same rules, little money) ---------------------
p2 <- panel[to_comp %in% TIER2 & season != 2020L & group %in% c("domestic", "eu", "noneu")]
p2[, gb2_post := as.integer(to_comp == "GB2" & season >= 2021L)]
m_t2 <- fepois(n ~ i(group, gb2_post, ref = "domestic") | to_team_id^group + season^group + to_team_id^season,
               data = p2, cluster = ~to_team_id)
f2 <- foreign[to_comp %in% TIER2 & covid == FALSE]; f2[, gb2_post := as.integer(to_comp == "GB2") * post]
m_t2s <- feols(is_eu ~ gb2_post | to_team_id + season, data = f2, cluster = ~to_team_id)
cat("\n== (e) Championship vs Segunda, Serie B, 2. Bundesliga, Ligue 2\n")
print(round(coeftable(m_t2)[, 1:2], 3)); print(round(coeftable(m_t2s)[, 1:2], 3))

## ---- (f) Scotland composition -----------------------------------------------------------
SMALL <- c("NL1", "BE1", "PO1", "A1", "C1", "DK1", "GR1", "TS1", "PL1", "KR1")
fs <- foreign[to_comp %in% c("SC1", SMALL) & covid == FALSE]; fs[, sco_post := as.integer(to_comp == "SC1") * post]
m_sco <- feols(is_eu ~ sco_post | to_team_id + season, data = fs, cluster = ~to_team_id)
cat("\n== (f) Scotland vs other small leagues: EU share of foreign signings\n"); print(round(coeftable(m_sco)[, 1:2], 3))

## ---- (g) placebo-league inference ---------------------------------------------------------
cat("\n== (g) Placebo leagues: each pool league treated as if it were England\n")
fp <- foreign[to_comp %in% c("GB1", POOL) & covid == FALSE]
pl <- panel[to_comp %in% c("GB1", POOL) & season != 2020L & group %in% c("domestic", "eu", "noneu")]
res <- rbindlist(lapply(c("GB1", POOL), function(L) {
  d1 <- if (L == "GB1") fp else fp[to_comp != "GB1"]
  d1[, tp := as.integer(to_comp == L) * post]
  s1 <- coef(feols(is_eu ~ tp | to_team_id + season, data = d1))[["tp"]]
  d2 <- if (L == "GB1") copy(pl) else pl[to_comp != "GB1"]
  d2[, tp := as.integer(to_comp == L & season >= 2021L)]
  m2 <- fepois(n ~ i(group, tp, ref = "domestic") | to_team_id^group + season^group + to_team_id^season, data = d2)
  cf <- coef(m2)
  data.table(league = L, eu_share = s1, ddd_eu = cf[grep("eu:", names(cf))][1], ddd_noneu = cf[grep("noneu:", names(cf))][1])
}))
print(res[order(eu_share)], digits = 3)
rank_p <- function(v) mean(v <= v[res$league == "GB1"])
cat(sprintf("\nRank-based p-values (share of leagues with an estimate at least as low as England's):\n  EU share: %.2f | DDD EU: %.2f | DDD non-EU (as high): %.2f\n",
            rank_p(res$eu_share), rank_p(res$ddd_eu), mean(res$ddd_noneu >= res[league == "GB1", ddd_noneu])))
fwrite(res, file.path(TAB, "placebo_leagues.csv"))
sink()
