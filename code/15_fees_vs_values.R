# 15_fees_vs_values.R
# Kotz's comment on the response paper: compensation is not the same as a negotiated fee.
# Here: the price premium in 7.3 uses Transfermarkt market values (crowd estimates). Re-estimate it on the
# fees actually paid, check whether fees moved away from values, and recompute the rent on paid fees only.
suppressMessages({library(data.table); library(fixest)})
ROOT <- path.expand("~/Documents/ECON1432_brexit_football")
CLEAN <- file.path(ROOT, "data/clean"); TAB <- file.path(ROOT, "output/tables")
t5 <- fread(cmd = paste("gzcat", shQuote(file.path(CLEAN, "signings_big5_with_records.csv.gz"))))
sink(file.path(TAB, "15_fees_vs_values.txt"), split = TRUE)
t5[, lmv := log(mv)]
t5[, paid := transfer_type == "Transfer" & !is.na(fee) & fee > 0]
t5[, lfee := fifelse(paid, log(fee), NA_real_)]
t5[, gap := lfee - lmv]

cat("== How EU signings to England were made, 2021/22-2024/25 vs 2014/15-2019/20\n")
print(t5[eng == 1 & group == "eu" & covid == FALSE,
         .(n = .N, loan = round(mean(transfer_type == "Loan"), 2),
           free = round(mean(transfer_type == "Transfer" & (is.na(fee) | fee == 0)), 2),
           paid = round(mean(paid), 2)), by = post][order(post)])

f <- "~ i(group, eng_post, ref = 'domestic') + pre_eb + pre1 + age + I(age^2) | to_comp^season + group^season + to_comp^group + to_team_id + main_position"
m <- function(y, d) feols(as.formula(paste(y, f)), data = d, cluster = ~to_team_id)
cat("\n== Quality-adjusted price, DDD (domestic base): market value vs negotiated fee\n")
etable(m("lmv", t5), m("lmv", t5[paid == TRUE]), m("lfee", t5[paid == TRUE]), m("gap", t5[paid == TRUE]),
       headers = c("value, all", "value, paid only", "fee, paid only", "fee - value"),
       keep = "group", digits = 3, fitstat = ~n)

cat("\n== Probability that a signing involves a fee (permanent transfer with fee > 0), DDD\n")
etable(feols(paid ~ i(group, eng_post, ref = "domestic") | to_comp^season + group^season + to_comp^group + to_team_id,
             data = t5, cluster = ~to_team_id), keep = "group", digits = 3, fitstat = ~n)

cat("\n== Rent on paid fees only, EU signings to England 2021/22-2024/25\n")
eu_post <- t5[eng == 1 & group == "eu" & season %between% c(2021L, 2024L)]
cat(sprintf("all EU signings: %d; total market value EUR %.0f m/season\n", nrow(eu_post), eu_post[!is.na(mv), sum(mv)] / 4e6))
cat(sprintf("paid transfers: %d; total fees EUR %.0f m/season\n", eu_post[paid == TRUE, .N], eu_post[paid == TRUE, sum(fee)] / 4e6))
b_fee <- coef(m("lfee", t5[paid == TRUE]))[["group::eu:eng_post"]]
for (b in c(b_fee, 0.213, 0.166))
  cat(sprintf("premium %.3f on paid fees -> EUR %.0f m per season\n", b, eu_post[paid == TRUE, sum(fee * (1 - exp(-b)))] / 4e6))
sink()

## ---- dual nationals: same test on negotiated fees ----------------------------------------------
sink(file.path(TAB, "15_fees_vs_values.txt"), append = TRUE, split = TRUE)
src <- readLines(file.path(ROOT, "code/01_build_transfers.R"))
eval(parse(text = src[grep("^UK <-", src):(grep("^KEEP_LEAGUES", src))]))
EUROPE_OTHER <- c("Serbia", "Bosnia-Herzegovina", "Montenegro", "North Macedonia", "Albania", "Kosovo",
                  "Ukraine", "Russia", "Belarus", "Moldova", "Georgia", "Armenia", "Azerbaijan", "Türkiye",
                  "Monaco", "Andorra", "San Marino", "Faroe Islands", "Israel", "Kazakhstan")
prof <- fread(cmd = paste("gzcat", shQuote(file.path(ROOT, "data/raw/salimt/player_profiles.csv.gz"))), select = c("player_id", "citizenship"))
pr2 <- prof[, .(player_id, cits = strsplit(fifelse(is.na(citizenship), "", citizenship), "\\s{2,}"))]
pr2[, dual := vapply(cits, function(x) any(x %in% EU) && any(!(x %in% c(EU, UK, EUROPE_OTHER, "Ireland")) & x != ""), TRUE)]
fd <- merge(t5[group %in% c("eu", "noneu")], pr2[, .(player_id, dual)], by = "player_id", all.x = TRUE)
fd[, is_dual := as.integer(dual)]
fn <- fd[is_dual == 1 | group == "noneu"]
dq <- function(y, d) feols(as.formula(paste(y, "~ is_dual * eng_post + pre_eb + pre1 + age + I(age^2) | to_team_id + season + main_position")), d, cluster = ~to_team_id)
cat("\n== Dual nationals vs pure non-EU, England x post (record held fixed): value vs fee\n")
etable(dq("lmv", fn), dq("lmv", fn[paid == TRUE]), dq("lfee", fn[paid == TRUE]),
       headers = c("value, all", "value, paid only", "fee, paid only"), keep = "is_dual", digits = 3, fitstat = ~n)
sink()
