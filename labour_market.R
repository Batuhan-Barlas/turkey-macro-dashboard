# Download monthly TurkStat labour market indicators using the SDMX API.
# TUIK_API_KEY is supplied by the caller; credentials are never stored here.
fetch_tuik_labour <- function(api_key = Sys.getenv("TUIK_API_KEY")) {
  if (!nzchar(api_key)) {
    stop("Set TUIK_API_KEY in your local environment or GitHub Actions secret.")
  }

  source("R/tuik_sdmx_download_final_batch.R", encoding = "UTF-8")
  token <- get_tuik_token(api_key)
  if (!nzchar(token)) stop("TurkStat did not return an access token.")

  download <- function(dataflow, indicators, seasonal_adjustment) {
    raw <- tuik_cek2(
      dataflow = dataflow,
      filters = list(
        FREQ = "M",
        REF_AREA = "TR",
        INDICATOR = if (dataflow == "DF_ISGUCU_AYLIK_TEMEL_ISGUCU_C") "ISGI_TIG" else "ISGI_ITG",
        SEASONAL_ADJUST = seasonal_adjustment,
        ISGUCU_GOSTERGE = indicators,
        TEMEL_YAS = "Y_GE15",
        SEX = "_T"
      ),
      startPeriod = "2005",
      token = token
    )

    required <- c("ObsDimension", "ISGUCU_GOSTERGE", "ObsValue")
    missing <- setdiff(required, names(raw))
    if (length(missing)) {
      stop("Unexpected TurkStat labour response; missing: ", paste(missing, collapse = ", "))
    }

    raw <- raw[, required, drop = FALSE]
    raw$ISGUCU_GOSTERGE <- as.character(raw$ISGUCU_GOSTERGE)
    raw$date <- as.Date(paste0(as.character(raw$ObsDimension), "-01"))
    raw$value <- suppressWarnings(as.numeric(as.character(raw$ObsValue)))
    if (anyNA(raw$date) || anyDuplicated(raw[c("date", "ISGUCU_GOSTERGE")])) {
      stop("Invalid or duplicate monthly TurkStat labour observations.")
    }
    if (any(!is.finite(raw$value))) {
      stop("Non-numeric TurkStat labour observations.")
    }

    wide <- tidyr::pivot_wider(
      raw[, c("date", "ISGUCU_GOSTERGE", "value")],
      names_from = "ISGUCU_GOSTERGE",
      values_from = "value"
    )
    absent <- setdiff(indicators, names(wide))
    if (length(absent)) {
      stop("TurkStat labour series missing: ", paste(absent, collapse = ", "))
    }
    wide[order(wide$date), c("date", indicators), drop = FALSE]
  }

  basic <- download(
    "DF_ISGUCU_AYLIK_TEMEL_ISGUCU_C",
    c("6", "7", "8"),
    "S"
  )
  supplementary <- download(
    "DF_ISGUCU_AYLIK_TAMAMLAYICI_GOSTERGE_C",
    c("10", "11"),
    "Y"
  )

  names(basic) <- c("date", "LABOUR_FORCE_PARTICIPATION_RATE", "EMPLOYMENT_RATE", "UNEMPLOYMENT_RATE")
  names(supplementary) <- c("date", "POTENTIAL_LF_AND_UNEMPLOYMENT", "TOTAL_UNDERUTILIZATION_RATE")
  list(basic = basic, supplementary = supplementary)
}
