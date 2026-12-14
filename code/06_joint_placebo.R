# 06_joint_placebo.R
# Where do the three UK leagues (Premier League, Championship, Scottish Premiership) fall in the
# distribution of "post-2021 change in EU share of foreign signings" across all 22 leagues?
suppressMessages({library(data.table); library(fixest)})
ROOT <- path.expand("~/Documents/ECON1432_brexit_football")
tr <- fread(cmd = paste("gzcat", shQuote(file.path(ROOT, "data/clean/transfers_in.csv.gz"))))
f <- tr[group %in% c("eu", "noneu") & covid == FALSE]
f[, `:=`(is_eu = as.integer(group == "eu"), post = as.integer(date >= as.IDate("2021-01-01")))]
UKL <- c("GB1", "GB2", "SC1"); leagues <- sort(unique(f$to_comp))
res <- rbindlist(lapply(leagues, function(L) {
  d <- f[!(to_comp %in% UKL) | to_comp == L]          # each league vs all non-UK leagues
  d[, tp := as.integer(to_comp == L) * post]
  m <- feols(is_eu ~ tp | to_team_id + season, data = d, cluster = ~to_team_id)
  data.table(league = L, est = coef(m)[["tp"]], se = se(m)[["tp"]], n = sum(d$to_comp == L))
}))
setorder(res, est); res[, rank := .I]; print(res, digits = 3)
k <- res[league %in% UKL, max(rank)]; N <- nrow(res)
cat(sprintf("\nAll three UK leagues rank in the bottom %d of %d. Chance of that under random assignment: %.4f\n",
            k, N, choose(k, 3) / choose(N, 3)))
fwrite(res, file.path(ROOT, "output/tables/placebo_all_leagues_eu_share.csv"))
