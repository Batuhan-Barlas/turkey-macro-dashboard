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

reserve_swap_decomp_codes <- c(
  FX_swap_other_debt = 'TP.DOVVARNC.K40',
  FX_swap_position = 'TP.DOVVARNC.K14',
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
reserve_swap_decomp <- fetch(
  reserve_swap_decomp_codes, '04-01-2002', 3,
  'weekly FX and gold swap decomposition'
)
reserve_weekly <- merge(
  reserve_weekly,
  reserve_swap_decomp,
  by = 'date', all.x = TRUE, sort = TRUE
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

# Swap decomposition series are USD-denominated stocks. Convert million USD
# to USD billions; the underlying reserves table calculations remain separate.
swap_decomp_codes <- names(reserve_swap_decomp_codes)
for (nm in swap_decomp_codes) {
  reserve_weekly[[nm]] <- reserve_weekly[[nm]] / 1000
}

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

# Table-based FX and gold positions. Liabilities are summed by denomination;
# swaps are excluded because they are not part of this balance-sheet breakdown.
reserve_weekly$FX_Liabilities_Decomp <- rowSums(reserve_weekly[c(
  'Liab_BD_RR_FX', 'Liab_BD_DB_FX129', 'Liab_BD_DB_FX131',
  'Liab_fc_letter', 'Liab_FB', 'Treasury_FX'
)], na.rm = FALSE)
reserve_weekly$Gold_Liabilities_Decomp <- rowSums(reserve_weekly[c(
  'Liab_BD_RR_Gold', 'Liab_BD_DB_Gold132', 'Liab_BD_DB_Gold136',
  'Treasury_Gold'
)], na.rm = FALSE)
reserve_weekly$FX_Swap_Other_Debt_Neg <- -abs(reserve_weekly$FX_swap_other_debt)
reserve_weekly$FX_Swap_Position_Neg <- -abs(reserve_weekly$FX_swap_position)
reserve_weekly$Gold_Swap_Foreign <- reserve_weekly$Gold_swap_sell -
  reserve_weekly$Gold_swap_tl
reserve_weekly$Gold_Swap_Local <- -reserve_weekly$Gold_swap_buy
reserve_weekly$Gold_Position_Decomp <- reserve_weekly$GR_Gold -
  reserve_weekly$Gold_Liabilities_Decomp + reserve_weekly$Gold_Swap_Foreign +
  reserve_weekly$Gold_Swap_Local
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
prior_values <- function(source_date, source_value, target_date, max_age = Inf) {
  ix <- findInterval(as.numeric(target_date), as.numeric(source_date))
  value <- rep(NA_real_, length(target_date))
  ok <- ix > 0
  value[ok] <- source_value[ix[ok]]
  age <- rep(Inf, length(target_date))
  age[ok] <- as.numeric(target_date[ok] - source_date[ix[ok]])
  value[age > max_age] <- NA_real_
  value
}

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
reserve_weekly$Net_reserves_ex_swaps <- reserve_weekly$Net_reserves -
  reserve_weekly$swap_total
reserve_weekly$Net_foreign_assets_ex_swaps <- reserve_weekly$Net_foreign_assets -
  reserve_weekly$swap_total

# Match the two chart positions to the table's unchanged ex-swaps benchmark.
# Any difference between the detailed categories and the benchmark is shown as
# an explicit FX reconciliation component instead of being hidden in a swap leg.
reserve_weekly$FX_Position_Before_Reconciliation <- reserve_weekly$GR_FX -
  reserve_weekly$FX_Liabilities_Decomp + reserve_weekly$FX_Swap_Other_Debt_Neg +
  reserve_weekly$FX_Swap_Position_Neg
reserve_weekly$FX_Position_Reconciliation <- reserve_weekly$Net_foreign_assets_ex_swaps -
  reserve_weekly$FX_Position_Before_Reconciliation -
  reserve_weekly$Gold_Position_Decomp
reserve_weekly$Net_FX_Decomp <- reserve_weekly$FX_Position_Before_Reconciliation +
  reserve_weekly$FX_Position_Reconciliation
reserve_weekly$Net_Gold_Decomp <- reserve_weekly$Gold_Position_Decomp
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
  RES_FX_LIABILITIES_DECOMP = list(reserve_weekly, 'FX_Liabilities_Decomp_Neg', 'FX Liabilities (decomposition)'),
  RES_FX_SWAP_OTHER_DEBT = list(reserve_weekly, 'FX_Swap_Other_Debt_Neg', 'FX swap: other debt accounts'),
  RES_FX_SWAP_POSITION = list(reserve_weekly, 'FX_Swap_Position_Neg', 'FX swap position'),
  RES_FX_POSITION_RECONCILIATION = list(reserve_weekly, 'FX_Position_Reconciliation', 'FX position reconciliation'),
  RES_NET_FX_DECOMP = list(reserve_weekly, 'Net_FX_Decomp', 'Net FX Position (decomposition)'),
  RES_GOLD_LIABILITIES_DECOMP = list(reserve_weekly, 'Gold_Liabilities_Decomp_Neg', 'Gold Liabilities (decomposition)'),
  RES_GOLD_SWAP_FOREIGN = list(reserve_weekly, 'Gold_Swap_Foreign', 'Foreign gold / FX swap'),
  RES_GOLD_SWAP_LOCAL = list(reserve_weekly, 'Gold_Swap_Local', 'Local gold / TL swap'),
  RES_NET_GOLD_DECOMP = list(reserve_weekly, 'Net_Gold_Decomp', 'Net Gold Position (decomposition)'),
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
  RES_FX_LIABILITIES_DECOMP='FX-denominated liabilities listed in the reserve decomposition, shown as a negative contribution; converted to USD billions',
  RES_FX_SWAP_OTHER_DEBT='TP.DOVVARNC.K40, represented as a negative FX swap contribution; USD bn',
  RES_FX_SWAP_POSITION='TP.DOVVARNC.K14, represented as a negative FX swap contribution; USD bn',
  RES_FX_POSITION_RECONCILIATION='Residual required to reconcile the detailed FX and gold positions to the unchanged CBRT Net FX Position (excl swaps) table series',
  RES_NET_FX_DECOMP='FX (HQLA) less FX liabilities and FX swap positions, with a visible reconciliation to the unchanged ex-swaps benchmark',
  RES_GOLD_LIABILITIES_DECOMP='Gold-denominated liabilities listed in the reserve decomposition, shown as a negative contribution; converted to USD billions',
  RES_GOLD_SWAP_FOREIGN='TP.SWAPTEKTAR.SWAPXSATIMSTOKUSDTUTAR minus TP.SWAPTEKTAR.SWAPASTOKUSDTUTAR; USD bn',
  RES_GOLD_SWAP_LOCAL='Negative TP.SWAPTEKTAR.SWAPXALIMSTOKUSDTUTAR; USD bn',
  RES_NET_GOLD_DECOMP='Gold assets less gold liabilities plus mapped foreign and local gold swap positions',
  RES_SWAPS_FOREIGN='Historical CBRT swap workbook; latest published foreign-CB value carried forward',
  RES_SWAPS_TOTAL='Reported total from historical workbook; beyond its last date, local EVDS swap legs plus carried-forward foreign-CB swaps',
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
  RES_FX_LIABILITIES_DECOMP='TP.BL088, TP.BL129, TP.BL131, TP.BL092, TP.BL117, TP.BL097, TP.BL0821, TP.DK.USD.A.YTL',
  RES_FX_SWAP_OTHER_DEBT='TP.DOVVARNC.K40',
  RES_FX_SWAP_POSITION='TP.DOVVARNC.K14',
  RES_FX_POSITION_RECONCILIATION='Derived from detailed FX/gold positions and RES_NET_FX_EX_SWAPS',
  RES_NET_FX_DECOMP='TP.BL003, TP.BL005, TP.BL006, TP.BL007, TP.BL035; FX liabilities; TP.DOVVARNC.K40, TP.DOVVARNC.K14; TP.DK.USD.A.YTL',
  RES_GOLD_LIABILITIES_DECOMP='TP.BL089, TP.BL132, TP.BL136, TP.BL0822, TP.DK.USD.A.YTL',
  RES_GOLD_SWAP_FOREIGN='TP.SWAPTEKTAR.SWAPXSATIMSTOKUSDTUTAR, TP.SWAPTEKTAR.SWAPASTOKUSDTUTAR',
  RES_GOLD_SWAP_LOCAL='TP.SWAPTEKTAR.SWAPXALIMSTOKUSDTUTAR',
  RES_NET_GOLD_DECOMP='TP.AB.C1; gold-liability components; gold swap stocks; TP.DK.USD.A.YTL',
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
    'CBRT weekly swap publications; inputs/reserve_swaps.csv'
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
