# Install once: install.packages(c("httr", "rvest", "xml2", "readxl", "dplyr", "readr"))
# Run from the folder where you want to keep the historical CSV.

fetch_tcmb_reserves <- function(output_dir = tempdir()) {
  page_url <- paste0('https://tcmb.gov.tr/wps/wcm/connect/TR/TCMB+TR/',
    'Main+Menu/Istatistikler/Odemeler+Dengesi+ve+Ilgili+Istatistikler/',
    'Uluslararasi+Rezervler+ve+Doviz+Likiditesi/')
  response <- httr::RETRY('GET', page_url, httr::user_agent('Mozilla/5.0'),
    httr::timeout(60), times = 3)
  httr::stop_for_status(response)
  links <- xml2::read_html(httr::content(response, 'raw')) |>
    rvest::html_elements('a[href]') |> rvest::html_attr('href')
  links <- unique(grep('URDL_[0-9]{8}\\.zip', links, value = TRUE, ignore.case = TRUE))
  if (!length(links)) stop('No URDL ZIP link found')
  dates <- as.Date(sub('.*URDL_([0-9]{8})\\.zip.*', '\\1', links,
    ignore.case = TRUE), '%Y%m%d')
  if (all(is.na(dates))) stop('No valid publication dates')
  i <- which.max(dates)
  url <- xml2::url_absolute(links[i], response$url)
  filename <- paste0('URDL_', format(dates[i], '%Y%m%d'), '.zip')
  tmp <- tempfile(fileext = '.zip')
  on.exit(unlink(tmp), add = TRUE)
  response <- httr::RETRY('GET', url, httr::user_agent('Mozilla/5.0'),
    httr::add_headers(Referer = page_url), httr::write_disk(tmp, overwrite = TRUE),
    httr::timeout(120), times = 3)
  httr::stop_for_status(response)
  expected <- sub('\\.zip$', '.xlsx', filename)
  stopifnot(expected %in% basename(unzip(tmp, list = TRUE)$Name))
  dir.create(output_dir, recursive = TRUE, showWarnings = FALSE)
  path <- file.path(output_dir, filename)
  stopifnot(file.copy(tmp, path, overwrite = TRUE))
  message('Downloaded: ', path)
  path
}

parse_urdl <- function(zip_path) {
  stopifnot(file.exists(zip_path))
  entries <- unzip(zip_path, list = TRUE)$Name
  members <- grep('(^|/)URDL_[0-9]{8}\\.xlsx$', entries, value = TRUE, ignore.case = TRUE)
  stopifnot(length(members) == 1L)
  publication <- as.Date(sub('.*URDL_([0-9]{8})\\.xlsx$', '\\1', members, ignore.case = TRUE), '%Y%m%d')
  tmp <- tempfile(); dir.create(tmp)
  on.exit(unlink(tmp, recursive = TRUE), add = TRUE)
  workbook <- unzip(zip_path, files = members, exdir = tmp, junkpaths = TRUE)
  raw <- readxl::read_excel(workbook, sheet = 'URDL',
    range = readxl::cell_limits(c(9, 2), c(NA, NA)),
    col_names = FALSE, col_types = 'list', .name_repair = 'minimal')
  as_text <- function(x) if (length(x) == 0L || is.na(x)) NA_character_ else as.character(x)
  labels <- vapply(raw[[1]], as_text, character(1))
  # Normalize the occasional whitespace inside a published series code.
  labels_clean <- sub('\\. +([ivx]+) ', '.\\1 ', labels, perl = TRUE)
  ids <- sub('^((?:IV|III|II|I)\\.[A-Za-z0-9.]+) .*$', '\\1', labels_clean, perl = TRUE)
  ids <- sub('\\.$', '', ids)
  valid <- !is.na(labels) & grepl('^(IV|III|II|I)\\.[A-Za-z0-9.]+ ', labels_clean)
  parts <- list()
  for (j in seq.int(2L, ncol(raw))) {
    h <- raw[[j]][[1]]
    # Excel date cells are returned as POSIXct in list columns.
    if (!inherits(h, c('POSIXt', 'Date'))) next
    date <- as.Date(h, tz = 'UTC')
    if (is.na(date)) next
    cells <- raw[[j]]
    numeric_cell <- vapply(cells, function(x) length(x) == 1L && is.numeric(x) && !inherits(x, c('Date','POSIXt')) && !is.na(x), logical(1))
    if (any(valid & !numeric_cell & vapply(cells, function(x) length(x) == 1L && !is.na(x), logical(1)))) stop('Unexpected nonnumeric indicator value')
    keep <- valid & numeric_cell
    values <- vapply(cells[keep], as.numeric, numeric(1))
    parts[[length(parts)+1L]] <- data.frame(date = date, series_id = ids[keep], label = labels[keep], value = values, unit = ifelse(ids[keep] == 'I.A.4.i', 'million_troy_oz', 'million_usd'), source_file = basename(members), publication_date = publication)
  }
  if (!length(parts)) stop('No weekly dates detected')
  out <- dplyr::bind_rows(parts)
  stopifnot(!anyDuplicated(out[c('date','series_id')]), max(out$date) == publication, all(c('I.A','I.A.1','I.A.4','II.2') %in% out$series_id))
  required <- c('II.2', 'II.3', 'II.3.e.i', 'II.3.e.ii', 'II.3.f.i', 'II.3.f.ii')
  for (d in as.character(unique(out$date))) {
    stopifnot(all(required %in% out$series_id[out$date == as.Date(d)]))
  }
  dplyr::arrange(out, date, series_id)
}

accumulate_urdl <- function(new, csv_path) {
  old <- if (file.exists(csv_path)) readr::read_csv(csv_path, col_types = readr::cols(date = readr::col_date(), series_id = readr::col_character(), label = readr::col_character(), value = readr::col_double(), unit = readr::col_character(), source_file = readr::col_character(), publication_date = readr::col_date())) else new[0, ]
  # Newer publications win, even when an old ZIP is processed again.
  merged <- dplyr::bind_rows(new, old) |>
    dplyr::arrange(dplyr::desc(publication_date)) |>
    dplyr::distinct(date, series_id, .keep_all = TRUE) |>
    dplyr::arrange(date, series_id)
  stopifnot(!anyDuplicated(merged[c('date','series_id')]))
  dir.create(dirname(csv_path), recursive = TRUE, showWarnings = FALSE)
  tmp <- tempfile(tmpdir = dirname(csv_path))
  on.exit(unlink(tmp), add = TRUE)
  readr::write_csv(merged, tmp)
  if (file.exists(csv_path) && !file.copy(csv_path, paste0(csv_path, '.bak'), overwrite = TRUE))
    stop('Could not back up existing history')
  if (!file.rename(tmp, csv_path)) {
    if (!file.copy(tmp, csv_path, overwrite = TRUE))
      stop('Could not update history; restore from .bak if needed')
  }
  merged
}

# Run the entire pipeline. Set zip_path to a local ZIP for an offline test.
update_tcmb_reserves <- function(zip_path = NULL, csv_path = 'inputs/weekly_reserves.csv') {
  if (is.null(zip_path)) zip_path <- fetch_tcmb_reserves()
  new <- parse_urdl(zip_path)
  history <- accumulate_urdl(new, csv_path)
  message('Observations: ', nrow(history), '; weeks: ', length(unique(history$date)),
    '; range: ', min(history$date), ' to ', max(history$date))
  invisible(history)
}

if (sys.nframe() == 0L) {
  args <- commandArgs(trailingOnly = TRUE)
  update_tcmb_reserves(if (length(args)) args[1] else NULL)
}
