# 01_build_transfers.R
# Builds the transfer-level sample and the club x season x group panel.
# Input: salimt Transfermarkt scrape (data/raw/salimt). Output: data/clean/.
suppressMessages(library(data.table))
ROOT  <- path.expand("~/Documents/ECON1432_brexit_football")
RAW   <- file.path(ROOT, "data/raw")
CLEAN <- file.path(ROOT, "data/clean")
rd <- function(f, ...) fread(cmd = paste("gzcat", shQuote(file.path(RAW, f))), ...)

## ---- country sets (Transfermarkt spellings) --------------------------------
UK <- c("England", "Scotland", "Wales", "Northern Ireland", "United Kingdom",
        "Gibraltar", "Jersey", "Guernsey", "Isle of Man", "Bermuda", "Montserrat",
        "British Virgin Islands", "Turks- and Caicosinseln", "Falkland Islands")
FR_OVERSEAS <- c("Guadeloupe", "Martinique", "French Guiana", "Réunion", "Mayotte",
                 "Saint-Martin", "Tahiti", "Neukaledonien")
NL_OVERSEAS <- c("Curacao", "Aruba", "Sint Maarten", "Bonaire")
EU27 <- c("Austria", "Belgium", "Bulgaria", "Croatia", "Cyprus", "Czech Republic",
          "Denmark", "Estonia", "Finland", "France", "Germany", "Greece", "Hungary",
          "Ireland", "Italy", "Latvia", "Lithuania", "Luxembourg", "Malta",
          "Netherlands", "Poland", "Portugal", "Romania", "Slovakia", "Slovenia",
          "Spain", "Sweden")
EU <- c(EU27, "Iceland", "Liechtenstein", "Norway", "Switzerland",  # EEA + Swiss
        FR_OVERSEAS, NL_OVERSEAS)

# Country (or countries) whose citizens count as domestic in each league
LEAGUE_COUNTRY <- list(
  GB1 = UK, GB2 = UK, SC1 = UK,
  ES1 = "Spain", IT1 = "Italy", L1 = "Germany", FR1 = c("France", FR_OVERSEAS),
  NL1 = c("Netherlands", NL_OVERSEAS), BE1 = "Belgium", PO1 = "Portugal",
  A1 = "Austria", C1 = "Switzerland", DK1 = "Denmark", GR1 = "Greece",
  TS1 = "Czech Republic", PL1 = "Poland", KR1 = "Croatia", TR1 = "Türkiye",
  ES2 = "Spain", IT2 = "Italy", L2 = "Germany", FR2 = c("France", FR_OVERSEAS))
UK_LEAGUES <- c("GB1", "GB2", "SC1")
BIG5  <- c("GB1", "ES1", "IT1", "L1", "FR1")
SMALL <- c("SC1", "NL1", "BE1", "PO1", "A1", "C1", "DK1", "GR1", "TS1", "PL1", "KR1")
TIER2 <- c("GB2", "ES2", "IT2", "L2", "FR2")
KEEP_LEAGUES <- c(BIG5, SMALL, TIER2, "TR1")

## ---- club league membership by season ----------------------------------------
tcs <- rd("salimt/team_competitions_seasons.csv.gz",
          select = c("club_id", "season_id", "competition_id",
                     "season_league_level_level_number", "season_rank", "team_name"))
setnames(tcs, c("season_id", "season_league_level_level_number", "season_rank"),
         c("season", "tier", "rank"))
setorder(tcs, club_id, season, tier)
tcs <- unique(tcs, by = c("club_id", "season"))

children <- unique(rd("salimt/team_children.csv.gz",
                      select = c("parent_team_id", "child_team_id")),
                   by = "child_team_id")

## ---- transfers ---------------------------------------------------------------
tr <- rd("salimt/transfer_history.csv.gz")
tr[, date := as.IDate(transfer_date)]
tr <- tr[transfer_type %in% c("Transfer", "Loan") & !is.na(date) &
           date >= as.IDate("2014-06-01") & date <= as.IDate("2025-09-30")]
tr[, `:=`(season = fifelse(month(date) >= 6L, year(date), year(date) - 1L),
          window = fifelse(month(date) >= 6L, "summer", "winter"))]

# destination club's league that season
tr <- merge(tr, tcs[, .(to_team_id = club_id, season, to_comp = competition_id,
                        to_tier = tier, to_rank = rank)],
            by = c("to_team_id", "season"), all.x = TRUE)
tr <- tr[to_comp %in% KEEP_LEAGUES]

# selling club: map youth/reserve sides to their parent club, then find its league
tr <- merge(tr, children[, .(from_team_id = child_team_id, from_parent = parent_team_id)],
            by = "from_team_id", all.x = TRUE)
tr[, from_main := fifelse(is.na(from_parent), from_team_id, from_parent)]
tr[, sell_season := fifelse(window == "summer", season - 1L, season)]
tr <- merge(tr, tcs[, .(from_main = club_id, sell_season = season,
                        from_comp = competition_id, from_tier = tier, from_rank = rank)],
            by = c("from_main", "sell_season"), all.x = TRUE)
tr[, from_youth := !is.na(from_parent)]
tr[, internal := from_main == to_team_id]          # promoted from own academy/B team
tr[, from_free := from_team_name %in% c("Without Club", "Unknown", "Career break", "Retired")]
tr <- tr[internal == FALSE]
tr <- unique(tr, by = c("player_id", "date", "to_team_id"))

## ---- player citizenships and groups -------------------------------------------
pr <- rd("salimt/player_profiles.csv.gz",
         select = c("player_id", "date_of_birth", "citizenship", "main_position", "position"))
pc <- pr[!is.na(citizenship) & citizenship != "",
         .(country = trimws(unlist(strsplit(citizenship, "\\s{2,}")))), by = player_id]
flags <- pc[, .(has_uk = any(country %in% UK),
                has_irl = any(country == "Ireland"),
                has_eu = any(country %in% EU),
                eu_only_cro = all(country[country %in% EU] == "Croatia") & any(country == "Croatia"),
                n_cit = .N,
                cit1 = country[1]), by = player_id]
dom_map <- data.table(to_comp = rep(names(LEAGUE_COUNTRY), lengths(LEAGUE_COUNTRY)),
                      country = unlist(LEAGUE_COUNTRY))
dom_pairs <- unique(merge(pc, dom_map, by = "country", allow.cartesian = TRUE)[, .(player_id, to_comp)])
dom_pairs[, domestic := TRUE]

tr <- merge(tr, flags, by = "player_id", all.x = TRUE)
tr <- merge(tr, dom_pairs, by = c("player_id", "to_comp"), all.x = TRUE)
tr[is.na(domestic), domestic := FALSE]
tr[, uk_league := to_comp %in% UK_LEAGUES]
tr[, group := fcase(
  is.na(has_eu), "unknown",
  domestic, "domestic",
  uk_league & has_irl, "irish",
  has_eu, "eu",
  has_uk, "uk",           # only reachable outside UK leagues
  default = "noneu")]
# Croatian nationals faced UK transitional work controls until 30 June 2018
tr[, cro_transition := uk_league & group == "eu" & eu_only_cro & date < as.IDate("2018-07-01")]

pr[, dob := as.IDate(date_of_birth)]
tr <- merge(tr, pr[, .(player_id, dob, main_position, position)], by = "player_id", all.x = TRUE)
tr[, age := as.numeric(date - dob) / 365.25]

## ---- treatment and sample flags --------------------------------------------------
tr[, `:=`(
  eng   = to_comp == "GB1",
  post  = date >= as.IDate("2021-01-01"),
  covid = date >= as.IDate("2020-03-01") & date <= as.IDate("2021-03-31"),
  loan  = transfer_type == "Loan",
  mv    = fifelse(value_at_transfer > 0, as.numeric(value_at_transfer), NA_real_),
  fee   = fifelse(transfer_fee > 0, as.numeric(transfer_fee), NA_real_),
  sell_big5 = from_comp %in% BIG5,
  sell_top  = !is.na(from_tier) & from_tier == 1)]
tr[, sell_band := fcase(from_comp %in% BIG5, "big5_top",
                        !is.na(from_tier) & from_tier == 1, "other_top",
                        !is.na(from_tier), "lower_div",
                        from_free, "free_agent",
                        default = "youth_or_unknown")]

setcolorder(tr, c("player_id", "date", "season", "window", "to_comp", "to_team_id",
                  "to_team_name", "from_team_id", "from_team_name", "from_comp", "group"))
fwrite(tr, file.path(CLEAN, "transfers_in.csv.gz"))

## ---- club x season x group panel (counts incl. zeros) -----------------------------
clubs <- tcs[competition_id %in% KEEP_LEAGUES & season %between% c(2014L, 2025L),
             .(to_team_id = club_id, season, to_comp = competition_id)]
grp_by_league <- function(l) {
  if (l %in% UK_LEAGUES) c("domestic", "irish", "eu", "noneu") else c("domestic", "eu", "uk", "noneu")
}
panel <- clubs[, .(group = grp_by_league(to_comp)), by = .(to_team_id, season, to_comp)]
cnt <- tr[covid == FALSE, .(n = .N, n_perm = sum(!loan)), by = .(to_team_id, season, group)]
panel <- merge(panel, cnt, by = c("to_team_id", "season", "group"), all.x = TRUE)
panel[is.na(n), `:=`(n = 0L, n_perm = 0L)]
fwrite(panel, file.path(CLEAN, "panel_club_season_group.csv.gz"))

## ---- quick report -------------------------------------------------------------------
cat("transfers kept:", nrow(tr), "\n")
print(tr[, .N, by = .(to_comp)][order(-N)])
print(dcast(tr[to_comp %in% BIG5 & covid == FALSE], to_comp ~ group, value.var = "player_id", fun.aggregate = length))
cat("unknown citizenship share:", tr[, mean(group == "unknown")], "\n")
cat("sell_band mix (big5):\n"); print(tr[to_comp %in% BIG5, .N, by = sell_band][order(-N)])
