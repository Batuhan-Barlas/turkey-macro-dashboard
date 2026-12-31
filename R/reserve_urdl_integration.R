# URDL values are published in USD millions; the dashboard uses USD billions.
read_urdl_history <- function(path = 'inputs/weekly_reserves.csv') {
  x <- read.csv(path, stringsAsFactors = FALSE, check.names = FALSE)
  x$date <- as.Date(x$date)
  stopifnot(!anyNA(x$date), !anyDuplicated(x[c('date', 'series_id')]))
  x
}

urdl_values <- function(history, id, dates) {
  x <- history[history$series_id == id & history$unit == 'million_usd', ]
  x$value[match(dates, x$date)] / 1000
}

# Only use a matched daily observation for both domestic legs. No zero-fill
# or stale domestic observation when deriving a new foreign-CB residual.
refresh_swap_history <- function(old, urdl, local) {
  dates <- sort(unique(urdl$date))
  total <- -(urdl_values(urdl, 'II.2', dates) + urdl_values(urdl, 'II.3', dates))
  ix <- match(dates, local$date)
  right <- local$Local_right[ix]
  wrong <- local$Local_wrong[ix]
  # Existing exact-date workbook legs are a safe fallback for seeded weeks.
  old_ix <- match(dates, old$time)
  missing_pair <- !is.finite(right) | !is.finite(wrong)
  right[missing_pair] <- old$Local_right[old_ix[missing_pair]]
  wrong[missing_pair] <- old$Local_wrong[old_ix[missing_pair]]
  ok <- is.finite(total) & is.finite(right) & is.finite(wrong)
  if (any(!ok)) message('URDL swap update: missing matched inputs for ',
                         paste(dates[!ok], collapse = ', '), '; retaining history')
  local_net <- right[ok] - wrong[ok]
  new <- data.frame(time = dates[ok], 'Swaps with Local Banks' = local_net,
    'Swaps with Foreign CBs' = total[ok] - local_net, 'Total Swaps' = total[ok],
    Local_right = right[ok], Local_wrong = wrong[ok], check.names = FALSE)
  merged <- rbind(old[!old$time %in% new$time, names(new), drop = FALSE], new)
  merged <- merged[order(merged$time), , drop = FALSE]
  stopifnot(!anyDuplicated(merged$time))
  merged
}

persist_swap_history <- function(x, path = 'inputs/reserve_swaps.csv') {
  tmp <- tempfile(tmpdir = dirname(path))
  on.exit(unlink(tmp), add = TRUE)
  write.csv(x, tmp, row.names = FALSE, quote = FALSE)
  if (!file.rename(tmp, path)) {
    backup <- paste0(path, '.bak')
    if (!file.copy(path, backup, overwrite = TRUE)) stop('Cannot back up swap history')
    if (!file.copy(tmp, path, overwrite = TRUE)) stop('Cannot replace swap history; restore backup')
  }
}
