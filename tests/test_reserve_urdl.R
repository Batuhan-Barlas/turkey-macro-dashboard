# Offline regression test: no API keys or network required.
source('R/reserve_urdl_integration.R')
source('R/update_tcmb_reserves.R')
u <- read_urdl_history('tests/fixtures/urdl_20261218.csv')
parsed <- parse_urdl('tests/fixtures/URDL_20261218.zip')
idx <- match(paste(u$date, u$series_id), paste(parsed$date, parsed$series_id))
stopifnot(nrow(parsed) == nrow(u), !anyNA(idx), all(abs(parsed$value[idx] - u$value) < 1e-9))
old <- read.csv('tests/fixtures/reserve_swaps_20261218.csv', check.names = FALSE)
old$time <- as.Date(old$time)
d <- as.Date('2026-12-18')
local <- data.frame(date = d, Local_right = 17.575077, Local_wrong = 3.67978499)
updated <- refresh_swap_history(old, u, local)
r <- updated[updated$time == d, ]
stopifnot(abs(r[['Total Swaps']] - 30.396) < 1e-9,
          abs(r[['Swaps with Local Banks']] - 13.89529201) < 1e-9,
          abs(r[['Swaps with Foreign CBs']] - 16.50070799) < 1e-9,
          nrow(updated) == nrow(old),
          identical(updated, refresh_swap_history(updated, u, local)))
# A new weekly date with absent EVDS legs must not create a false split.
new <- u[u$date == d, ]; new$date <- d + 7
new$publication_date <- d + 7
extended <- rbind(u, new)
stopifnot(nrow(refresh_swap_history(updated, extended, local)) == nrow(updated))
local <- rbind(local, data.frame(date = d + 7, Local_right = 20, Local_wrong = 2))
next_history <- refresh_swap_history(updated, extended, local)
stopifnot(nrow(next_history) == nrow(updated) + 1,
          abs(tail(next_history[['Swaps with Foreign CBs']], 1) - 12.396) < 1e-9)
# Accumulator must prefer a newer publication, and be repeatable.
old_pub <- readr::read_csv('tests/fixtures/urdl_20261218.csv', show_col_types = FALSE)
path <- tempfile(fileext = '.csv')
first <- accumulate_urdl(old_pub, path)
second <- accumulate_urdl(old_pub, path)
stopifnot(isTRUE(all.equal(as.data.frame(first), as.data.frame(second), check.attributes = FALSE)))
revised <- old_pub[old_pub$date == d & old_pub$series_id == 'II.2', ]
revised$publication_date <- d + 7
revised$value <- revised$value - 1
third <- accumulate_urdl(revised, path)
fourth <- accumulate_urdl(old_pub, path)
stopifnot(isTRUE(all.equal(as.data.frame(third), as.data.frame(fourth), check.attributes = FALSE)), nrow(third) == nrow(first))
unlink(c(path, paste0(path, '.bak')))
message('Offline URDL regression checks passed')
