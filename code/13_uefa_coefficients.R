# 13_uefa_coefficients.R
# Did English clubs fall behind in Europe after free movement ended? UEFA association
# (country) coefficient points per season, 2009/10-2025/26, from Bert Kassies' archive
# (kassiesa.net). Season points = points won by a country's clubs / number of clubs entered.
suppressMessages({library(data.table); library(fixest)})
ROOT <- path.expand("~/Documents/ECON1432_brexit_football")
TAB <- file.path(ROOT, "output/tables")
sink(file.path(TAB, "13_uefa_coefficients.txt"), split = TRUE)
u <- fread(file.path(ROOT, "data/raw/extra/uefa_country_coefficients.csv"))
u[grepl("^T.*rkiye$", country), country := "Turkey"]   # renamed in 2022
u[, season := 2000L + as.integer(substr(season, 1, 2))]
top <- u[season %between% c(2009L, 2019L) & country != "Russia", .(m = mean(points)), by = country][order(-m)][1:12, country]  # Russia banned from 2022
u <- u[country %in% top]
# season points are rescaled by format changes (2018, 2021, 2024): compare within season via
# each country's share of the season total among the top 12, and its rank
u[, `:=`(share = points / sum(points), rank = frank(-points, ties.method = "min")), by = season]
u[, `:=`(eng = as.integer(country == "England"), post = as.integer(season >= 2021L))]
cat("Top-12 associations by 2009-19 mean:", paste(top, collapse = ", "), "\n\n")
cat("England vs ES/DE/IT/FR: season points and within-season rank\n")
w <- dcast(u[country %in% c("England", "Spain", "Germany", "Italy", "France")], season ~ country, value.var = "points")
print(w, digits = 3)
cat("\nEngland's rank among the top 12, by season:\n"); print(u[eng == 1, .(season, rank)][, paste(season, rank, sep = ":")])
cat("\n== DiD on share of top-12 season points (country + season FE), 2009/10-2025/26 excl. 2020/21\n")
m1 <- feols(share ~ eng:post | country + season, u[season != 2020L], vcov = "hetero")
m2 <- feols(share ~ eng:post | country + season, u[season != 2020L & country %in% c("England", "Spain", "Germany", "Italy", "France")], vcov = "hetero")
etable(m1, m2, headers = c("vs top 12", "vs big 5"), digits = 4, fitstat = ~n)
cat("\nPermutation (each of the 12 associations as the placebo 'treated' unit), rank of England's DiD:\n")
pl <- sapply(top, function(k) { d <- copy(u[season != 2020L]); d[, tr := as.integer(country == k) * post]
  coef(feols(share ~ tr | country + season, d))[["tr"]] })
print(round(sort(pl, decreasing = TRUE), 4))
cat(sprintf("England ranks %d of %d (one-sided p = %.3f)\n", which(names(sort(pl, decreasing = TRUE)) == "England"),
            length(pl), mean(pl >= pl["England"])))
cat("\nMean share of top-12 points, pre (2014-19) vs post (2021-25):\n")
print(dcast(u[season %between% c(2014L, 2025L) & season != 2020L & country %in% c("England", "Spain", "Germany", "Italy", "France"),
              .(share = round(mean(share), 3)), by = .(country, post)], country ~ post, value.var = "share"))
sink()
