# Central bank reserves and FX position.
# Requires fetch(), add(), and the EVDS_API_KEY-backed EVDS client in update_data.R.

reserve_weekly_codes <- c(
  GR_Gold = 'TP.AB.C1',
  GR_FX_SDR_control = 'TP.AB.C2',
  Foreign_GR = 'TP.AB.A02',
  Foreign = 'TP.AB.A10',
  Net_reserves = 'TP.AB.N06',
  Gross_reserves = 'TP.AB.N07',
  Liabilities = 'TP.AB.N08',
  Bank_deposits = 'TP.AB.N09',
  IMF_SDR = 'TP.AB.N10',
  ForBank_OtherDep = 'TP.AB.N11',
  GR_FX_Sec = 'TP.BL005',
  GR_SDR = 'TP.BL035',
  Liab_BD = 'TP.BL084',
  Liab_BD_RR = 'TP.BL087',
  Liab_BD_RR_FX = 'TP.BL088',
  Liab_BD_RR_Gold = 'TP.BL089',
  Liab_BD_DB = 'TP.BL085',
  Liab_BD_DB_FX129 = 'TP.BL129',
  Liab_BD_DB_FX131 = 'TP.BL131',
  Liab_BD_DB_Gold132 = 'TP.BL132',
  Liab_BD_DB_Coll = 'TP.BL130',
  Liab_BD_DB_Gold136 = 'TP.BL136',
  Liab_SDR = 'TP.BL099',
  Liab_FB = 'TP.BL097',
  Liab_OD = 'TP.BL091',
  GR_FX_Cur = 'TP.BL003',
  GR_FX_Dep1 = 'TP.BL006',
  GR_FX_Dep2 = 'TP.BL007',
  IMF_Tranche = 'TP.BL008',
  Legal_claims = 'TP.BL039',
  Rediscount_cr = 'TP.BL030',
  Liab_for_cit = 'TP.BL092',
  Liab_letter = 'TP.BL117',
  Pub_dep = 'TP.BL081',
  Treasury_FX = 'TP.BL0821',
  Treasury_Gold = 'TP.BL0822',
  Other = 'TP.BL116'
)

reserve_swap_monthly_codes <- c(
  FX_swap_position = 'TP.DOVVARNC.K14',
  Gold_FX_K41 = 'TP.DOVVARNC.K41',
  Gold_FX_K45 = 'TP.DOVVARNC.K45',
  Gold_FX_K42 = 'TP.DOVVARNC.K42',
  Gold_FX_K46 = 'TP.DOVVARNC.K46'
)

reserve_gold_swap_daily_codes <- c(
  Gold_swap_sell = 'TP.SWAPTEKTAR.SWAPXSATIMSTOKUSDTUTAR',
  Gold_swap_tl = 'TP.SWAPTEKTAR.SWAPASTOKUSDTUTAR',
  Gold_swap_buy = 'TP.SWAPTEKTAR.SWAPXALIMSTOKUSDTUTAR'
)

reserve_daily_codes <- c(
  USDTRY = 'TP.DK.USD.A.YTL',
  Foreign_GR = 'TP.AB.A02',
  Foreign = 'TP.AB.A10'
)

reserve_local_swap_codes <- c(
  Local_right = 'TP.SWAPTEKTAR.TOTALSTOKALIMYONLU',
  Local_wrong = 'TP.SWAPTEKTAR.TOTALSTOKSATIMYONLU'
)

reserve_weekly <- fetch(
  reserve_weekly_codes, '04-01-2002', 3,
  'weekly central bank reserves and balance-sheet details'
)
reserve_fx_daily <- fetch(
  reserve_daily_codes, '04-01-2002', 1,
  'daily central bank FX position and USD/TRY'
)
reserve_local_swaps <- fetch(
  reserve_local_swap_codes, '04-01-2021', 1,
  'daily domestic swap positions'
)

reserve_weekly <- merge(
  reserve_weekly,
  reserve_fx_daily[c('date', 'USDTRY')],
  by = 'date', all = FALSE, sort = TRUE
)
reserve_swap_monthly <- fetch(
  reserve_swap_monthly_codes, '04-01-2002', 5,
  'monthly FX and foreign gold/FX swap positions'
)
reserve_gold_swap_daily <- fetch(
  reserve_gold_swap_daily_codes, '04-01-2002', 1,
  'daily local gold swap positions'
)

# Match the Shiny pipeline's units and signs: TRY-denominated balance-sheet
# stocks become USD billions; C1/C2 values are divided by 1,000 as in source.
try_balance_sheet <- c(
  'Foreign_GR', 'Foreign', 'Net_reserves', 'Gross_reserves', 'Liabilities',
  'Bank_deposits', 'IMF_SDR', 'ForBank_OtherDep',
  'GR_FX_Sec', 'GR_SDR', 'Liab_BD', 'Liab_BD_RR', 'Liab_BD_RR_FX',
  'Liab_BD_RR_Gold', 'Liab_BD_DB', 'Liab_BD_DB_FX129', 'Liab_BD_DB_FX131',
  'Liab_BD_DB_Gold132', 'Liab_BD_DB_Coll', 'Liab_BD_DB_Gold136',
  'Treasury_FX', 'Treasury_Gold', 'Liab_SDR', 'Liab_FB', 'Liab_OD', 'GR_FX_Cur',
  'GR_FX_Dep1', 'GR_FX_Dep2', 'IMF_Tranche', 'Legal_claims',
  'Rediscount_cr', 'Liab_for_cit', 'Liab_letter', 'Pub_dep', 'Other'
)
for (nm in try_balance_sheet) {
  reserve_weekly[[nm]] <- reserve_weekly[[nm]] / reserve_weekly$USDTRY / 1e6
}
for (nm in c('Liabilities', 'Bank_deposits', 'IMF_SDR', 'ForBank_OtherDep')) {
  reserve_weekly[[nm]] <- -reserve_weekly[[nm]]
}
reserve_weekly$GR_Gold <- reserve_weekly$GR_Gold / 1000
reserve_weekly$GR_FX_SDR_control <- reserve_weekly$GR_FX_SDR_control / 1000

reserve_weekly$GR_FX_Dep <- reserve_weekly$GR_FX_Dep1 +
  reserve_weekly$GR_FX_Dep2 - reserve_weekly$GR_SDR
reserve_weekly$GR_IMF_SDR <- reserve_weekly$IMF_Tranche + reserve_weekly$GR_SDR
reserve_weekly$GR_FX <- reserve_weekly$GR_FX_Cur +
  reserve_weekly$GR_FX_Sec + reserve_weekly$GR_FX_Dep
reserve_weekly$Off_Reserves <- reserve_weekly$GR_FX +
  reserve_weekly$GR_Gold + reserve_weekly$GR_IMF_SDR

# Estimate non-international gold as the gap between the published gross and
# calculated official reserve measures; this residual can include definition
# and coverage differences and is not a direct gold-price valuation.
reserve_weekly$Non_Int_gold <- reserve_weekly$Gross_reserves -
  reserve_weekly$Off_Reserves
reserve_weekly$Other_assets <- reserve_weekly$Foreign_GR -
  reserve_weekly$Gross_reserves - reserve_weekly$Legal_claims
reserve_weekly$Liab_fc_letter <- reserve_weekly$Liab_for_cit +
  reserve_weekly$Liab_letter
reserve_weekly$Gross_TR_depo <- reserve_weekly$Pub_dep +
  reserve_weekly$IMF_Tranche
reserve_weekly$Treasury_Depo <- reserve_weekly$Gross_TR_depo -
  reserve_weekly$Liab_SDR
reserve_weekly$Liabilities_control <- reserve_weekly$Liab_BD_DB +
  reserve_weekly$Liab_BD_RR_FX + reserve_weekly$Liab_BD_RR_Gold +
  reserve_weekly$Liab_fc_letter + reserve_weekly$Liab_FB +
  reserve_weekly$Liab_SDR
reserve_weekly$Net_foreign_assets <- reserve_weekly$Foreign_GR -
  reserve_weekly$Foreign
reserve_weekly$Liab_SDR_neg <- -reserve_weekly$Liab_SDR

# Full FX and gold balance-sheet components from the latest user-provided
# classification. Treasury FX/Gold inputs are used as reported (each includes
# SDR); TP.BL116 is classified as FX Other Liabilities.
reserve_weekly$FX_Liabilities_Decomp <- rowSums(reserve_weekly[c(
  'Liab_BD_RR_FX', 'Liab_BD_DB_FX129', 'Liab_BD_DB_FX131',
  'Liab_fc_letter', 'Liab_FB', 'Treasury_FX', 'Other'
)], na.rm = FALSE)
reserve_weekly$Gold_Liabilities_Decomp <- rowSums(reserve_weekly[c(
  'Liab_BD_RR_Gold', 'Liab_BD_DB_Gold132', 'Liab_BD_DB_Gold136',
  'Treasury_Gold'
)], na.rm = FALSE)
reserve_weekly$FX_Assets_Decomp <- reserve_weekly$GR_FX +
  reserve_weekly$GR_IMF_SDR + reserve_weekly$Legal_claims +
  reserve_weekly$Other_assets
reserve_weekly$Gold_Assets_Decomp <- reserve_weekly$GR_Gold +
  reserve_weekly$Non_Int_gold
reserve_weekly$FX_Liabilities_Decomp_Neg <- -reserve_weekly$FX_Liabilities_Decomp
reserve_weekly$Gold_Liabilities_Decomp_Neg <- -reserve_weekly$Gold_Liabilities_Decomp

# Historical swap totals and the foreign-central-bank component come from
# the supplied workbook. Domestic daily swap legs are refreshed from EVDS.
swap_history <- read.csv(
  'inputs/reserve_swaps.csv', stringsAsFactors = FALSE,
  check.names = FALSE
)
required_swap_columns <- c(
  'time', 'Swaps with Local Banks', 'Swaps with Foreign CBs',
  'Total Swaps', 'Local_right', 'Local_wrong'
)
if (!all(required_swap_columns %in% names(swap_history))) {
  stop('inputs/reserve_swaps.csv is missing required swap columns.')
}
swap_history$time <- as.Date(swap_history$time)
for (nm in required_swap_columns[-1]) swap_history[[nm]] <- as.numeric(swap_history[[nm]])
swap_history <- swap_history[order(swap_history$time), , drop = FALSE]
if (anyNA(swap_history$time) || anyDuplicated(swap_history$time)) {
  stop('Swap history contains invalid or duplicate dates.')
}

reserve_local_swaps$Local_right <- reserve_local_swaps$Local_right / 1000
reserve_local_swaps$Local_wrong <- reserve_local_swaps$Local_wrong / 1000
source('R/reserve_urdl_integration.R', encoding = 'UTF-8')
urdl_history <- read_urdl_history()
swap_history <- refresh_swap_history(swap_history, urdl_history, reserve_local_swaps)
persist_swap_history(swap_history)

prior_values <- function(source_date, source_value, target_date, max_age = Inf) {
  valid_source <- !is.na(source_date) & is.finite(source_value)
  source_date <- source_date[valid_source]
  source_value <- source_value[valid_source]
  if (!length(source_date)) return(rep(NA_real_, length(target_date)))
  ix <- findInterval(as.numeric(target_date), as.numeric(source_date))
  value <- rep(NA_real_, length(target_date))
  ok <- ix > 0
  value[ok] <- source_value[ix[ok]]
  age <- rep(Inf, length(target_date))
  age[ok] <- as.numeric(target_date[ok] - source_date[ix[ok]])
  value[age > max_age] <- NA_real_
  value
}

# Monthly and daily stock positions are sampled as-of the weekly reserve date.
# This keeps the weekly charts intact without pretending the monthly inputs
# contain weekly observations.
for (nm in names(reserve_swap_monthly_codes)) {
  reserve_weekly[[nm]] <- prior_values(
    reserve_swap_monthly$date, reserve_swap_monthly[[nm]], reserve_weekly$date
  ) / 1000
}
# Override monthly fallback only for exact weekly URDL dates.
urdl_map <- c(FX_swap_position = 'II.2', Gold_FX_K41 = 'II.3.e.i',
  Gold_FX_K42 = 'II.3.e.ii', Gold_FX_K45 = 'II.3.f.i', Gold_FX_K46 = 'II.3.f.ii')
for (nm in names(urdl_map)) {
  weekly_value <- urdl_values(urdl_history, urdl_map[[nm]], reserve_weekly$date)
  available <- is.finite(weekly_value)
  reserve_weekly[[nm]][available] <- weekly_value[available]
}
for (nm in names(reserve_gold_swap_daily_codes)) {
  reserve_weekly[[nm]] <- prior_values(
    reserve_gold_swap_daily$date, reserve_gold_swap_daily[[nm]], reserve_weekly$date
  ) / 1000
}
# Updated matched Gold/FX formula. This is a Gold asset and equal FX liability.
reserve_weekly$Gold_FX_Swap_Asset <-
  pmin(abs(reserve_weekly$Gold_FX_K41), reserve_weekly$Gold_FX_K45) +
  pmin(abs(reserve_weekly$Gold_FX_K42), abs(reserve_weekly$Gold_FX_K46))
reserve_weekly$FX_Swap_Decomp_Neg <- -abs(reserve_weekly$FX_swap_position) -
  reserve_weekly$Gold_FX_Swap_Asset
reserve_weekly$Gold_Swap_Decomp <- reserve_weekly$Gold_FX_Swap_Asset +
  reserve_weekly$Gold_swap_sell - reserve_weekly$Gold_swap_tl -
  reserve_weekly$Gold_swap_buy
reserve_weekly$Gold_Position_Decomp <- reserve_weekly$Gold_Assets_Decomp -
  reserve_weekly$Gold_Liabilities_Decomp + reserve_weekly$Gold_Swap_Decomp

reserve_weekly$swap_foreign <- prior_values(
  swap_history$time, swap_history[['Swaps with Foreign CBs']],
  reserve_weekly$date
)
reserve_weekly$swap_local_reported <- swap_history[['Swaps with Local Banks']][
  match(reserve_weekly$date, swap_history$time)
]
reserve_weekly$swap_total_reported <- swap_history[['Total Swaps']][
  match(reserve_weekly$date, swap_history$time)
]
reserve_weekly$local_right <- prior_values(
  reserve_local_swaps$date, reserve_local_swaps$Local_right,
  reserve_weekly$date, max_age = 7
)
reserve_weekly$local_wrong <- prior_values(
  reserve_local_swaps$date, reserve_local_swaps$Local_wrong,
  reserve_weekly$date, max_age = 7
)
reserve_weekly$swap_local <- ifelse(
  is.finite(reserve_weekly$swap_local_reported),
  reserve_weekly$swap_local_reported,
  reserve_weekly$local_right - ifelse(is.na(reserve_weekly$local_wrong), 0, reserve_weekly$local_wrong)
)
reserve_weekly$swap_total <- ifelse(
  is.finite(reserve_weekly$swap_total_reported),
  reserve_weekly$swap_total_reported,
  reserve_weekly$local_right - ifelse(is.na(reserve_weekly$local_wrong), 0, reserve_weekly$local_wrong) +
    ifelse(is.na(reserve_weekly$swap_foreign), 0, reserve_weekly$swap_foreign)
)
# Use published total even if the domestic legs have not arrived yet.
urdl_total <- -(urdl_values(urdl_history, 'II.2', reserve_weekly$date) +
  urdl_values(urdl_history, 'II.3', reserve_weekly$date))
published <- is.finite(urdl_total)
reserve_weekly$swap_total[published] <- urdl_total[published]
# Do not display an estimated split as a published split on unmatched weeks.
unmatched <- published & !reserve_weekly$date %in% swap_history$time
reserve_weekly$swap_foreign[unmatched] <- NA_real_
reserve_weekly$swap_local[unmatched] <- NA_real_
reserve_weekly$Net_reserves_ex_swaps <- reserve_weekly$Net_reserves -
  reserve_weekly$swap_total
reserve_weekly$Net_foreign_assets_ex_swaps <- reserve_weekly$Net_foreign_assets -
  reserve_weekly$swap_total

reserve_weekly$FX_Position_Decomp <- reserve_weekly$FX_Assets_Decomp +
  reserve_weekly$FX_Liabilities_Decomp_Neg + reserve_weekly$FX_Swap_Decomp_Neg
reserve_weekly$Net_Gold_Decomp <- reserve_weekly$Gold_Position_Decomp
reserve_weekly$Net_FX_Decomp <- reserve_weekly$FX_Position_Decomp
reserve_weekly$FX_Position_Combined_Check <- reserve_weekly$Net_FX_Decomp +
  reserve_weekly$Net_Gold_Decomp - reserve_weekly$Net_foreign_assets_ex_swaps

reserve_daily <- reserve_fx_daily
reserve_daily$Foreign_GR <- reserve_daily$Foreign_GR /
  reserve_daily$USDTRY / 1e6
reserve_daily$Foreign <- reserve_daily$Foreign /
  reserve_daily$USDTRY / 1e6
reserve_daily <- merge(
  reserve_daily,
  reserve_local_swaps,
  by = 'date', all.x = TRUE, sort = TRUE
)
reserve_daily$swap_foreign <- prior_values(
  swap_history$time, swap_history[['Swaps with Foreign CBs']],
  reserve_daily$date
)
reserve_daily$Total_Swap <- reserve_daily$Local_right -
  ifelse(is.na(reserve_daily$Local_wrong), 0, reserve_daily$Local_wrong) +
  ifelse(is.na(reserve_daily$swap_foreign), 0, reserve_daily$swap_foreign)
reserve_daily$Net_foreign_assets <- reserve_daily$Foreign_GR -
  reserve_daily$Foreign
reserve_daily$Net_foreign_assets_ex_swaps <- reserve_daily$Net_foreign_assets -
  reserve_daily$Total_Swap
reserve_daily$Net_foreign_assets_ex_swaps_change <- c(
  NA_real_, diff(reserve_daily$Net_foreign_assets_ex_swaps)
)
daily_change <- data.frame(
  date = reserve_daily$date,
  change = reserve_daily$Net_foreign_assets_ex_swaps_change
)
daily_change <- daily_change[is.finite(daily_change$change), , drop = FALSE]
daily_change$week_start <- daily_change$date -
  as.integer(format(daily_change$date, '%w'))
week_groups <- split(seq_len(nrow(daily_change)), daily_change$week_start)
weekly_change_rows <- lapply(week_groups, function(ix) {
  data.frame(
    date = max(daily_change$date[ix]),
    cumulative_change = sum(daily_change$change[ix])
  )
})
reserve_weekly_change <- do.call(rbind, weekly_change_rows)
rownames(reserve_weekly_change) <- NULL

reserve_series <- list(
  RES_FOREIGN_ASSETS = list(reserve_weekly, 'Foreign_GR', 'Foreign Assets'),
  RES_GROSS = list(reserve_weekly, 'Gross_reserves', 'Gross Reserves'),
  RES_OFFICIAL = list(reserve_weekly, 'Off_Reserves', 'Official Reserves'),
  RES_FX_HQLA = list(reserve_weekly, 'GR_FX', 'FX (HQLA)'),
  RES_CASH = list(reserve_weekly, 'GR_FX_Cur', 'Cash'),
  RES_DEPOSITS = list(reserve_weekly, 'GR_FX_Dep', 'Deposits'),
  RES_SECURITIES = list(reserve_weekly, 'GR_FX_Sec', 'Securities'),
  RES_GOLD = list(reserve_weekly, 'GR_Gold', 'Gold'),
  RES_SDR = list(reserve_weekly, 'GR_IMF_SDR', 'SDR'),
  RES_NON_INT_GOLD = list(reserve_weekly, 'Non_Int_gold', 'Non-international Gold'),
  RES_LEGAL_CLAIMS = list(reserve_weekly, 'Legal_claims', 'Claims under legal proceedings'),
  RES_OTHER_ASSETS = list(reserve_weekly, 'Other_assets', 'Other Assets'),
  RES_TOTAL_LIABILITIES = list(reserve_weekly, 'Foreign', 'Total Liabilities'),
  RES_GROSS_INT_LIABILITIES = list(reserve_weekly, 'Liabilities', 'Gross International Liabilities'),
  RES_BANK_DEPOSITS = list(reserve_weekly, 'Liab_BD', 'Bank Deposits'),
  RES_RR_CASH = list(reserve_weekly, 'Liab_BD_RR_FX', 'Reserve Requirements - Cash'),
  RES_RR_GOLD = list(reserve_weekly, 'Liab_BD_RR_Gold', 'Reserve Requirements - Gold'),
  RES_DOMESTIC_BANKS = list(reserve_weekly, 'Liab_BD_DB', 'Other (Cash, Gold, Collateral)'),
  RES_FOREIGN_CITIZENS_LETTERS = list(reserve_weekly, 'Liab_fc_letter', 'Foreign citizens + letters of credit'),
  RES_FOREIGN_BANKS = list(reserve_weekly, 'Liab_FB', 'Foreign Bank Deposits'),
  RES_SDR_LIABILITY = list(reserve_weekly, 'Liab_SDR', 'SDR liability'),
  RES_TREASURY_DEPOSITS = list(reserve_weekly, 'Treasury_Depo', 'Treasury deposits'),
  RES_GROSS_TREASURY_DEPOSITS = list(reserve_weekly, 'Gross_TR_depo', 'Gross Treasury deposits'),
  RES_NEG_SDR = list(reserve_weekly, 'Liab_SDR_neg', '-SDR'),
  RES_OTHER_LIABILITIES = list(reserve_weekly, 'Other', 'Other liabilities'),
  RES_NET_FX = list(reserve_weekly, 'Net_foreign_assets', 'CBRT Net FX Position'),
  RES_FX_ASSETS_DECOMP = list(reserve_weekly, 'FX_Assets_Decomp', 'FX Assets (decomposition)'),
  RES_FX_LIABILITIES_DECOMP = list(reserve_weekly, 'FX_Liabilities_Decomp_Neg', 'FX Liabilities (decomposition)'),
  RES_FX_SWAP_DECOMP = list(reserve_weekly, 'FX_Swap_Decomp_Neg', 'FX Swap Position (decomposition)'),
  RES_NET_FX_DECOMP = list(reserve_weekly, 'Net_FX_Decomp', 'Net FX Position (decomposition)'),
  RES_GOLD_ASSETS_DECOMP = list(reserve_weekly, 'Gold_Assets_Decomp', 'Gold Assets (decomposition)'),
  RES_GOLD_LIABILITIES_DECOMP = list(reserve_weekly, 'Gold_Liabilities_Decomp_Neg', 'Gold Liabilities (decomposition)'),
  RES_GOLD_SWAP_DECOMP = list(reserve_weekly, 'Gold_Swap_Decomp', 'Gold Swap Position (decomposition)'),
  RES_NET_GOLD_DECOMP = list(reserve_weekly, 'Net_Gold_Decomp', 'Net Gold Position (decomposition)'),
  RES_FX_GOLD_POSITION_CHECK = list(reserve_weekly, 'FX_Position_Combined_Check', 'FX plus gold position check'),
  RES_NET = list(reserve_weekly, 'Net_reserves', 'Net Reserves'),
  RES_SWAPS_LOCAL = list(reserve_weekly, 'swap_local', 'Swaps with Local Banks'),
  RES_SWAPS_FOREIGN = list(reserve_weekly, 'swap_foreign', 'Swaps with Foreign CBs'),
  RES_SWAPS_TOTAL = list(reserve_weekly, 'swap_total', 'Total Swaps'),
  RES_NET_FX_EX_SWAPS = list(reserve_weekly, 'Net_foreign_assets_ex_swaps', 'CBRT Net FX Position (excl swaps)'),
  RES_NET_EX_SWAPS = list(reserve_weekly, 'Net_reserves_ex_swaps', 'Net Reserves (excl swaps)'),
  RES_FOREIGN_ASSETS_DAILY = list(reserve_daily, 'Foreign_GR', 'Foreign Assets, daily'),
  RES_NET_FX_DAILY = list(reserve_daily, 'Net_foreign_assets', 'CBRT Net FX Position, daily'),
  RES_NET_FX_EX_SWAPS_DAILY = list(reserve_daily, 'Net_foreign_assets_ex_swaps', 'CBRT Net FX Position (excl swaps), daily'),
  RES_NET_FX_EX_SWAPS_CHANGE_DAILY = list(reserve_daily, 'Net_foreign_assets_ex_swaps_change', 'Change in FX Position, daily'),
  RES_NET_FX_EX_SWAPS_CHANGE_WEEKLY = list(reserve_weekly_change, 'cumulative_change', 'Weekly cumulative change in FX Position')
)

reserve_methods <- c(
  RES_FOREIGN_ASSETS='TP.AB.A02 in TRY, divided by USD/TRY and 1,000,000',
  RES_GROSS='TP.AB.N07 in TRY, divided by USD/TRY and 1,000,000',
  RES_OFFICIAL='Cash + securities + deposits + gold + IMF tranche and SDR components',
  RES_NET='TP.AB.N06 in TRY, divided by USD/TRY and 1,000,000',
  RES_NET_FX='Daily/weekly foreign assets less foreign liabilities; both converted to USD billions',
  RES_BANK_DEPOSITS='TP.BL084, total bank deposits; detail rows show reserve requirements and other bank liabilities',
  RES_OTHER_LIABILITIES='TP.BL116 converted from TRY to USD billions',
  RES_FX_ASSETS_DECOMP='FX HQLA + SDR asset + claims under legal proceedings + other assets; USD bn',
  RES_FX_LIABILITIES_DECOMP='FX reserve requirements + domestic-bank FX items + foreign citizens/letters + foreign banks + Treasury FX deposits + TP.BL116 Other liabilities; USD bn, shown negative',
  RES_FX_SWAP_DECOMP='Negative absolute K14 plus the negative FX-liability leg of the Gold/FX formula; weekly URDL preferred, monthly EVDS fallback; USD bn',
  RES_NET_FX_DECOMP='FX assets + negative FX liabilities + FX swap position; no reconciliation plug',
  RES_GOLD_ASSETS_DECOMP='Gold reserve assets + non-international gold estimate; USD bn',
  RES_GOLD_LIABILITIES_DECOMP='Gold-denominated liabilities listed in the reserve decomposition, shown as a negative contribution; converted to USD billions',
  RES_GOLD_SWAP_DECOMP='Weekly URDL or monthly EVDS Gold/FX asset: min(abs(K41),K45)+min(abs(K42),abs(K46)); plus daily local Gold/TL stock formula; as-of aligned to weekly dates and converted to USD bn',
  RES_NET_GOLD_DECOMP='Gold assets + negative gold liabilities + Gold swap position; no reconciliation plug',
  RES_FX_GOLD_POSITION_CHECK='Net FX Position + Net Gold Position minus unchanged CBRT Net FX Position (excl swaps); diagnostic difference that may reflect scope and timing gaps',
  RES_SWAPS_FOREIGN='Historical workbook and weekly URDL total minus matched domestic EVDS net swaps; latest foreign-CB value carried forward',
  RES_SWAPS_TOTAL='Weekly URDL -(II.2 + II.3)/1000 or historical workbook; otherwise local EVDS net swaps plus carried-forward foreign-CB swaps',
  RES_NET_EX_SWAPS='Net reserves less estimated total swaps',
  RES_NET_FX_EX_SWAPS='Net FX position less estimated total swaps',
  RES_NET_FX_EX_SWAPS_DAILY='Daily net FX position less domestic EVDS swap legs and carried-forward foreign-CB swaps',
  RES_NET_FX_EX_SWAPS_CHANGE_DAILY='First difference of daily CBRT Net FX Position excluding swaps; a directional proxy, not a direct intervention measure',
  RES_NET_FX_EX_SWAPS_CHANGE_WEEKLY='Sum of daily first differences of CBRT Net FX Position excluding swaps within each calendar week; dated at the last available observation of the week',
  RES_NON_INT_GOLD='Residual estimate: Gross Reserves minus Official Reserves; may include differences in definitions or coverage'
)

reserve_source_codes <- list(
  RES_FOREIGN_ASSETS='TP.AB.A02, TP.DK.USD.A.YTL',
  RES_GROSS='TP.AB.N07, TP.DK.USD.A.YTL',
  RES_OFFICIAL='TP.BL003, TP.BL005, TP.BL006, TP.BL007, TP.BL008, TP.BL035, TP.AB.C1',
  RES_FX_HQLA='TP.BL003, TP.BL005, TP.BL006, TP.BL007, TP.BL035',
  RES_CASH='TP.BL003', RES_DEPOSITS='TP.BL006, TP.BL007, TP.BL035',
  RES_SECURITIES='TP.BL005', RES_GOLD='TP.AB.C1',
  RES_SDR='TP.BL008, TP.BL035',
  RES_NON_INT_GOLD='TP.AB.N07, TP.BL003, TP.BL005, TP.BL006, TP.BL007, TP.BL008, TP.BL035',
  RES_LEGAL_CLAIMS='TP.BL039, TP.DK.USD.A.YTL',
  RES_OTHER_ASSETS='TP.AB.A02, TP.AB.N07, TP.BL039, TP.DK.USD.A.YTL',
  RES_TOTAL_LIABILITIES='TP.AB.A10, TP.DK.USD.A.YTL',
  RES_GROSS_INT_LIABILITIES='TP.AB.N08, TP.DK.USD.A.YTL',
  RES_RR_CASH='TP.BL088, TP.DK.USD.A.YTL', RES_RR_GOLD='TP.BL089, TP.DK.USD.A.YTL',
  RES_BANK_DEPOSITS='TP.BL084, TP.DK.USD.A.YTL',
  RES_DOMESTIC_BANKS='TP.BL085, TP.DK.USD.A.YTL',
  RES_FOREIGN_CITIZENS_LETTERS='TP.BL092, TP.BL117, TP.DK.USD.A.YTL',
  RES_FOREIGN_BANKS='TP.BL097, TP.DK.USD.A.YTL',
  RES_SDR_LIABILITY='TP.BL099, TP.DK.USD.A.YTL',
  RES_TREASURY_DEPOSITS='TP.BL081, TP.BL008, TP.BL099, TP.DK.USD.A.YTL',
  RES_GROSS_TREASURY_DEPOSITS='TP.BL081, TP.BL008, TP.DK.USD.A.YTL',
  RES_NEG_SDR='TP.BL099, TP.DK.USD.A.YTL',
  RES_OTHER_LIABILITIES='TP.BL116, TP.DK.USD.A.YTL',
  RES_NET_FX='TP.AB.A02, TP.AB.A10, TP.DK.USD.A.YTL',
  RES_FX_ASSETS_DECOMP='TP.BL003, TP.BL005, TP.BL006, TP.BL007, TP.BL008, TP.BL035, TP.BL039, TP.AB.A02, TP.AB.N07, TP.DK.USD.A.YTL',
  RES_FX_LIABILITIES_DECOMP='TP.BL088, TP.BL129, TP.BL131, TP.BL092, TP.BL117, TP.BL097, TP.BL0821, TP.BL116, TP.DK.USD.A.YTL',
  RES_FX_SWAP_DECOMP='Weekly URDL II.2, II.3.e.i/e.ii/f.i/f.ii; monthly TP.DOVVARNC.K14; TP.DOVVARNC.K41, TP.DOVVARNC.K45, TP.DOVVARNC.K42, TP.DOVVARNC.K46',
  RES_NET_FX_DECOMP='FX asset, FX liability and FX swap component series; no reconciliation plug',
  RES_GOLD_ASSETS_DECOMP='TP.AB.C1, TP.AB.N07, official reserve components',
  RES_GOLD_LIABILITIES_DECOMP='TP.BL089, TP.BL132, TP.BL136, TP.BL0822, TP.DK.USD.A.YTL',
  RES_GOLD_SWAP_DECOMP='Weekly URDL II.3.e.i/e.ii/f.i/f.ii; monthly TP.DOVVARNC.K41, K45, K42, K46; daily TP.SWAPTEKTAR.SWAPXSATIMSTOKUSDTUTAR, TP.SWAPTEKTAR.SWAPASTOKUSDTUTAR, TP.SWAPTEKTAR.SWAPXALIMSTOKUSDTUTAR',
  RES_NET_GOLD_DECOMP='Gold asset, Gold liability and Gold swap component series; no reconciliation plug',
  RES_FX_GOLD_POSITION_CHECK='Derived position identity against RES_NET_FX_EX_SWAPS; not forced to zero',
  RES_NET='TP.AB.N06, TP.DK.USD.A.YTL',
  RES_SWAPS_LOCAL='TP.SWAPTEKTAR.TOTALSTOKALIMYONLU, TP.SWAPTEKTAR.TOTALSTOKSATIMYONLU',
  RES_SWAPS_FOREIGN='inputs/reserve_swaps.csv',
  RES_SWAPS_TOTAL='TP.SWAPTEKTAR.TOTALSTOKALIMYONLU, TP.SWAPTEKTAR.TOTALSTOKSATIMYONLU; inputs/reserve_swaps.csv',
  RES_NET_FX_EX_SWAPS='TP.AB.A02, TP.AB.A10, TP.DK.USD.A.YTL; swap series and history',
  RES_NET_EX_SWAPS='TP.AB.N06, TP.DK.USD.A.YTL; swap series and history',
  RES_FOREIGN_ASSETS_DAILY='TP.AB.A02, TP.DK.USD.A.YTL',
  RES_NET_FX_DAILY='TP.AB.A02, TP.AB.A10, TP.DK.USD.A.YTL',
  RES_NET_FX_EX_SWAPS_DAILY='TP.AB.A02, TP.AB.A10, TP.DK.USD.A.YTL; swap series and history',
  RES_NET_FX_EX_SWAPS_CHANGE_DAILY='TP.AB.A02, TP.AB.A10, TP.DK.USD.A.YTL; swap series and history; daily first difference',
  RES_NET_FX_EX_SWAPS_CHANGE_WEEKLY='TP.AB.A02, TP.AB.A10, TP.DK.USD.A.YTL; swap series and history; weekly sum of daily first differences'
)

for (id in names(reserve_series)) {
  item <- reserve_series[[id]]
  data <- item[[1]]
  column <- item[[2]]
  title <- item[[3]]
  unit <- 'USD bn'
  if (id == 'RES_NON_INT_GOLD') unit <- 'USD bn, estimated'
  is_daily <- grepl('_DAILY$', id)
  transform <- if (id %in% names(reserve_methods)) unname(reserve_methods[id]) else
    'As published or derived from the source balance-sheet components'
  codes <- if (id %in% names(reserve_source_codes)) unname(reserve_source_codes[id]) else ''
  source <- if (id == 'RES_NON_INT_GOLD') {
    paste('CBRT EVDS', codes, 'residual estimate')
  } else if (id == 'RES_SWAPS_FOREIGN') {
    'CBRT weekly URDL and EVDS domestic swap legs; inputs/reserve_swaps.csv'
  } else if (grepl('SWAPS', id) || grepl('EX_SWAPS', id)) {
    paste('CBRT EVDS', codes, 'historical swaps: inputs/reserve_swaps.csv')
  } else {
    paste('CBRT EVDS', codes)
  }
  add(
    id, data$date, data[[column]], title, 'CENTRAL_BANK_RESERVES',
    if (is_daily) 'Diaria' else 'Semanal', unit,
    source,
    transform
  )
}
