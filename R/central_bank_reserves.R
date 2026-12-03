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
  Liab_BD_DB_Cash = 'TP.BL129',
  Liab_BD_DB_Coll = 'TP.BL130',
  Liab_BD_DB_Gold = 'TP.BL136',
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
  Other = 'TP.BL116',
  Non_Int_gold = 'TP.BL0451'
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

# Bloomberg's XAU Curncy input is replaced with the World Bank's monthly
# average gold price (USD/troy oz), licensed CC BY 4.0. The public commodity
# page links to the current historical workbook, so the workflow can follow
# its monthly revisions without a Bloomberg terminal or API key.
fetch_world_bank_gold <- function() {
  page_url <- 'https://www.worldbank.org/en/research/commodity-markets'
  page_response <- httr::GET(
    page_url,
    httr::user_agent('Turkey Macro Dashboard; public research use'),
    httr::timeout(60)
  )
  httr::stop_for_status(page_response)
  page <- rvest::read_html(httr::content(page_response, 'raw'))
  hrefs <- rvest::html_attr(rvest::html_elements(page, 'a'), 'href')
  urls <- unique(hrefs[grepl('CMO-Historical-Data-Monthly\\.xlsx', hrefs)])
  urls <- urls[grepl('^https://thedocs\\.worldbank\\.org/', urls)]
  if (length(urls) != 1) {
    stop('Could not identify the current World Bank monthly commodity workbook.')
  }

  workbook_response <- httr::GET(
    urls[[1]],
    httr::user_agent('Turkey Macro Dashboard; public research use'),
    httr::timeout(180)
  )
  httr::stop_for_status(workbook_response)
  path <- tempfile(fileext = '.xlsx')
  on.exit(unlink(path), add = TRUE)
  writeBin(httr::content(workbook_response, 'raw'), path)
  prices <- readxl::read_excel(
    path, sheet = 'Monthly Prices', skip = 3,
    .name_repair = 'minimal'
  )
  names(prices) <- trimws(names(prices))
  gold_col <- which(names(prices) == 'Gold')
  if (length(gold_col) != 1 || ncol(prices) < 2) {
    stop('Unexpected World Bank monthly gold workbook structure.')
  }

  raw_date <- prices[[1]]
  if (inherits(raw_date, 'Date')) {
    date <- as.Date(format(raw_date, '%Y-%m-01'))
  } else if (inherits(raw_date, 'POSIXt')) {
    date <- as.Date(format(raw_date, '%Y-%m-01'))
  } else if (is.numeric(raw_date)) {
    date <- as.Date(raw_date, origin = '1899-12-30')
    date <- as.Date(format(date, '%Y-%m-01'))
  } else {
    raw_date <- trimws(as.character(raw_date))
    date <- rep(as.Date(NA), length(raw_date))
    for (fmt in c('%Y-%m-%d', '%Y/%m/%d', '%d/%m/%Y', '%m/%d/%Y', '%b %Y')) {
      parsed <- suppressWarnings(as.Date(raw_date, format = fmt))
      date[is.na(date)] <- parsed[is.na(date)]
    }
    ym <- regexec('^([0-9]{4})[-/]?M?([0-9]{2})$', raw_date, ignore.case = TRUE)
    parts <- regmatches(raw_date, ym)
    parsed_ym <- as.Date(vapply(parts, function(x) {
      if (length(x) != 3) return(NA_character_)
      paste0(x[[2]], '-', x[[3]], '-01')
    }, character(1)))
    date[is.na(date)] <- parsed_ym[is.na(date)]
    date <- as.Date(format(date, '%Y-%m-01'))
  }
  value <- suppressWarnings(as.numeric(prices[[gold_col]]))
  out <- data.frame(date = date, gold_price = value)
  out <- out[!is.na(out$date) & is.finite(out$gold_price), , drop = FALSE]
  out <- out[order(out$date), , drop = FALSE]
  if (!nrow(out) || anyDuplicated(out$date)) {
    stop('World Bank monthly gold series has no valid, unique observations.')
  }
  message('World Bank gold: ', min(out$date), ' to ', max(out$date))
  out
}

gold_monthly <- fetch_world_bank_gold()

reserve_weekly <- merge(
  reserve_weekly,
  reserve_fx_daily[c('date', 'USDTRY')],
  by = 'date', all = FALSE, sort = TRUE
)

# Match the Shiny pipeline's units and signs: TRY-denominated balance-sheet
# stocks become USD billions; C1/C2 values are divided by 1,000 as in source.
try_balance_sheet <- c(
  'Foreign_GR', 'Foreign', 'Net_reserves', 'Gross_reserves', 'Liabilities',
  'Bank_deposits', 'IMF_SDR', 'ForBank_OtherDep',
  'GR_FX_Sec', 'GR_SDR', 'Liab_BD', 'Liab_BD_RR', 'Liab_BD_RR_FX',
  'Liab_BD_RR_Gold', 'Liab_BD_DB', 'Liab_BD_DB_Cash', 'Liab_BD_DB_Coll',
  'Liab_BD_DB_Gold', 'Liab_SDR', 'Liab_FB', 'Liab_OD', 'GR_FX_Cur',
  'GR_FX_Dep1', 'GR_FX_Dep2', 'IMF_Tranche', 'Legal_claims',
  'Rediscount_cr', 'Liab_for_cit', 'Liab_letter', 'Pub_dep', 'Other',
  'Non_Int_gold'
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

gold_match <- findInterval(reserve_weekly$date, gold_monthly$date)
reserve_weekly$gold_price <- ifelse(
  gold_match > 0,
  gold_monthly$gold_price[pmax(gold_match, 1)],
  NA_real_
)
reserve_weekly$Non_Int_gold <- reserve_weekly$Non_Int_gold /
  1e9 / 31.1034768 * reserve_weekly$gold_price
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
  RES_RR_CASH = list(reserve_weekly, 'Liab_BD_RR_FX', 'Reserve Requirements - Cash'),
  RES_RR_GOLD = list(reserve_weekly, 'Liab_BD_RR_Gold', 'Reserve Requirements - Gold'),
  RES_DOMESTIC_BANKS = list(reserve_weekly, 'Liab_BD_DB', 'Domestic Banks (Cash, Gold, Collateral)'),
  RES_FOREIGN_CITIZENS_LETTERS = list(reserve_weekly, 'Liab_fc_letter', 'Foreign citizens + letters of credit'),
  RES_FOREIGN_BANKS = list(reserve_weekly, 'Liab_FB', 'Foreign Banks'),
  RES_SDR_LIABILITY = list(reserve_weekly, 'Liab_SDR', 'SDR liability'),
  RES_TREASURY_DEPOSITS = list(reserve_weekly, 'Treasury_Depo', 'Treasury deposits'),
  RES_GROSS_TREASURY_DEPOSITS = list(reserve_weekly, 'Gross_TR_depo', 'Gross Treasury deposits'),
  RES_NEG_SDR = list(reserve_weekly, 'Liab_SDR_neg', '-SDR'),
  RES_SDR_DETAIL = list(reserve_weekly, 'Liab_SDR', 'SDR detail'),
  RES_NET_FX = list(reserve_weekly, 'Net_foreign_assets', 'CBRT Net FX Position'),
  RES_NET = list(reserve_weekly, 'Net_reserves', 'Net Reserves'),
  RES_SWAPS_LOCAL = list(reserve_weekly, 'swap_local', 'Swaps with Local Banks'),
  RES_SWAPS_FOREIGN = list(reserve_weekly, 'swap_foreign', 'Swaps with Foreign CBs'),
  RES_SWAPS_TOTAL = list(reserve_weekly, 'swap_total', 'Total Swaps'),
  RES_NET_FX_EX_SWAPS = list(reserve_weekly, 'Net_foreign_assets_ex_swaps', 'CBRT Net FX Position (excl swaps)'),
  RES_NET_EX_SWAPS = list(reserve_weekly, 'Net_reserves_ex_swaps', 'Net Reserves (excl swaps)'),
  RES_FOREIGN_ASSETS_DAILY = list(reserve_daily, 'Foreign_GR', 'Foreign Assets, daily'),
  RES_NET_FX_DAILY = list(reserve_daily, 'Net_foreign_assets', 'CBRT Net FX Position, daily'),
  RES_NET_FX_EX_SWAPS_DAILY = list(reserve_daily, 'Net_foreign_assets_ex_swaps', 'CBRT Net FX Position (excl swaps), daily')
)

reserve_methods <- c(
  RES_FOREIGN_ASSETS='TP.AB.A02 in TRY, divided by USD/TRY and 1,000,000',
  RES_GROSS='TP.AB.N07 in TRY, divided by USD/TRY and 1,000,000',
  RES_OFFICIAL='Cash + securities + deposits + gold + IMF tranche and SDR components',
  RES_NET='TP.AB.N06 in TRY, divided by USD/TRY and 1,000,000',
  RES_NET_FX='Daily/weekly foreign assets less foreign liabilities; both converted to USD billions',
  RES_SWAPS_FOREIGN='Historical CBRT swap workbook; latest published foreign-CB value carried forward',
  RES_SWAPS_TOTAL='Reported total from historical workbook; beyond its last date, local EVDS swap legs plus carried-forward foreign-CB swaps',
  RES_NET_EX_SWAPS='Net reserves less estimated total swaps',
  RES_NET_FX_EX_SWAPS='Net FX position less estimated total swaps',
  RES_NET_FX_EX_SWAPS_DAILY='Daily net FX position less domestic EVDS swap legs and carried-forward foreign-CB swaps',
  RES_NON_INT_GOLD='TP.BL0451 valued at the latest available World Bank monthly average gold price (USD/troy oz)'
)

reserve_source_codes <- list(
  RES_FOREIGN_ASSETS='TP.AB.A02, TP.DK.USD.A.YTL',
  RES_GROSS='TP.AB.N07, TP.DK.USD.A.YTL',
  RES_OFFICIAL='TP.BL003, TP.BL005, TP.BL006, TP.BL007, TP.BL008, TP.BL035, TP.AB.C1',
  RES_FX_HQLA='TP.BL003, TP.BL005, TP.BL006, TP.BL007, TP.BL035',
  RES_CASH='TP.BL003', RES_DEPOSITS='TP.BL006, TP.BL007, TP.BL035',
  RES_SECURITIES='TP.BL005', RES_GOLD='TP.AB.C1',
  RES_SDR='TP.BL008, TP.BL035', RES_NON_INT_GOLD='TP.BL0451',
  RES_LEGAL_CLAIMS='TP.BL039, TP.DK.USD.A.YTL',
  RES_OTHER_ASSETS='TP.AB.A02, TP.AB.N07, TP.BL039, TP.DK.USD.A.YTL',
  RES_TOTAL_LIABILITIES='TP.AB.A10, TP.DK.USD.A.YTL',
  RES_GROSS_INT_LIABILITIES='TP.AB.N08, TP.DK.USD.A.YTL',
  RES_RR_CASH='TP.BL088, TP.DK.USD.A.YTL', RES_RR_GOLD='TP.BL089, TP.DK.USD.A.YTL',
  RES_DOMESTIC_BANKS='TP.BL085, TP.DK.USD.A.YTL',
  RES_FOREIGN_CITIZENS_LETTERS='TP.BL092, TP.BL117, TP.DK.USD.A.YTL',
  RES_FOREIGN_BANKS='TP.BL097, TP.DK.USD.A.YTL',
  RES_SDR_LIABILITY='TP.BL099, TP.DK.USD.A.YTL',
  RES_TREASURY_DEPOSITS='TP.BL081, TP.BL008, TP.BL099, TP.DK.USD.A.YTL',
  RES_GROSS_TREASURY_DEPOSITS='TP.BL081, TP.BL008, TP.DK.USD.A.YTL',
  RES_NEG_SDR='TP.BL099, TP.DK.USD.A.YTL', RES_SDR_DETAIL='TP.BL099, TP.DK.USD.A.YTL',
  RES_NET_FX='TP.AB.A02, TP.AB.A10, TP.DK.USD.A.YTL',
  RES_NET='TP.AB.N06, TP.DK.USD.A.YTL',
  RES_SWAPS_LOCAL='TP.SWAPTEKTAR.TOTALSTOKALIMYONLU, TP.SWAPTEKTAR.TOTALSTOKSATIMYONLU',
  RES_SWAPS_FOREIGN='inputs/reserve_swaps.csv',
  RES_SWAPS_TOTAL='TP.SWAPTEKTAR.TOTALSTOKALIMYONLU, TP.SWAPTEKTAR.TOTALSTOKSATIMYONLU; inputs/reserve_swaps.csv',
  RES_NET_FX_EX_SWAPS='TP.AB.A02, TP.AB.A10, TP.DK.USD.A.YTL; swap series and history',
  RES_NET_EX_SWAPS='TP.AB.N06, TP.DK.USD.A.YTL; swap series and history',
  RES_FOREIGN_ASSETS_DAILY='TP.AB.A02, TP.DK.USD.A.YTL',
  RES_NET_FX_DAILY='TP.AB.A02, TP.AB.A10, TP.DK.USD.A.YTL',
  RES_NET_FX_EX_SWAPS_DAILY='TP.AB.A02, TP.AB.A10, TP.DK.USD.A.YTL; swap series and history'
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
    'CBRT EVDS TP.BL0451; World Bank Pink Sheet (CC BY 4.0)'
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
