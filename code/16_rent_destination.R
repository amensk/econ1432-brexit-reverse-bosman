# 16_rent_destination.R
# Kotz-type check on the rent figure in 7.3: (a) where the EU fees went (selling club's league),
# (b) the rent at the value premium measured in the fee sample itself (0.129), and the fee estimate's 95% interval.
suppressMessages({library(data.table)})
ROOT <- path.expand("~/Documents/ECON1432_brexit_football")
CLEAN <- file.path(ROOT, "data/clean"); TAB <- file.path(ROOT, "output/tables")
t5 <- fread(cmd = paste("gzcat", shQuote(file.path(CLEAN, "signings_big5_with_records.csv.gz"))))
sink(file.path(TAB, "16_rent_destination.txt"), split = TRUE)
t5[, paid := transfer_type == "Transfer" & !is.na(fee) & fee > 0]
eu_post <- t5[eng == 1 & group == "eu" & season %between% c(2021L, 2024L) & paid == TRUE]
cat("columns available:", paste(intersect(names(t5), c("from_comp","from_country","from_team_id","from_league","from_comp_country")), collapse = ", "), "\n")
fc <- intersect(names(t5), c("from_comp","from_league","from_country"))[1]
cat("seller column used:", fc, "\n")
print(eu_post[, .(n = .N, fees_m_season = round(sum(fee) / 4e6)), by = c(fc)][order(-fees_m_season)][1:15])
eng_codes <- c("GB1","GB2","GB3","GB4","England","ENG")
abroad <- eu_post[!(get(fc) %in% eng_codes), sum(fee)] / eu_post[, sum(fee)]
cat(sprintf("share of EU fees paid to clubs outside the English leagues: %.2f\n", abroad))
for (b in c(0.081, 0.129, 0.213))
  cat(sprintf("premium %.3f -> EUR %.0f m per season (abroad only: %.0f)\n", b,
              eu_post[, sum(fee * (1 - exp(-b)))] / 4e6, eu_post[!(get(fc) %in% eng_codes), sum(fee * (1 - exp(-b)))] / 4e6))
cat(sprintf("fee premium 95%% CI: %.2f to %.2f\n", 0.081 - 1.96 * 0.146, 0.081 + 1.96 * 0.146))
sink()
