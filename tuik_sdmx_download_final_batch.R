# ================================================================
# TUIK SDMX helper functions - consolidated final version
# Updated: 2026-08
#
# Compatibility goals:
#   token <- get_tuik_token(api_key)
#   dataflows <- tuik_dataflows(token)
#   dimensions <- tuik_dimensions(dataflow, version = "latest", token)
#   search <- tuik_search("uretim", token)
#   m <- tuik_meta_actual(dataflow, version = "latest", token = token)
#   tuik_meta_values(m, "DEGISIM_TUR")
#   tuik_meta_find_actual(m, "C23|mineral")
#   data <- tuik_cek2(dataflow, filters = list(...), token = token)
#
# Main design:
#   * No full detail=nodata series enumeration.
#   * Actual series/values are discovered from a small period probe.
#   * Codelist labels are read from the DSD references=children response
#     whenever available, avoiding one HTTP request per dimension.
#   * Multiple values in one filter dimension are supported with either
#       c("C23", "C24")
#     or
#       "C23+C24"
#     and are emitted as SDMX '+' keys.
# ================================================================

# ---- Packages ---------------------------------------------------
.required_packages <- c("httr", "xml2", "readsdmx", "dplyr", "purrr", "stringr")
.missing_packages <- .required_packages[
  !vapply(.required_packages, requireNamespace, logical(1), quietly = TRUE)
]
if (length(.missing_packages) > 0) {
  stop(
    "Missing required package(s): ", paste(.missing_packages, collapse = ", "),
    ". Install them before sourcing this script."
  )
}

# ---- Configuration / cache -------------------------------------
.tuik_base_url <- "https://nsiws.tuik.gov.tr/rest"
.tuik_token_url <- "https://giris.tuik.gov.tr/realms/web/protocol/openid-connect/token"
.tuik_cache <- new.env(parent = emptyenv())

`%||%` <- function(x, y) if (is.null(x)) y else x

.tuik_cache_get <- function(key) {
  if (exists(key, envir = .tuik_cache, inherits = FALSE)) {
    get(key, envir = .tuik_cache, inherits = FALSE)
  } else {
    NULL
  }
}

.tuik_cache_set <- function(key, value) {
  assign(key, value, envir = .tuik_cache)
  invisible(value)
}

tuik_clear_cache <- function() {
  rm(list = ls(envir = .tuik_cache, all.names = TRUE), envir = .tuik_cache)
  invisible(TRUE)
}

# ---- HTTP helpers ----------------------------------------------
.tuik_is_html_error_text <- function(txt) {
  if (is.null(txt) || length(txt) == 0 || is.na(txt[1])) return(FALSE)
  grepl(
    "404\\s*-\\s*File or directory not found|File or directory not found|<title>404|Not Found",
    txt[1], ignore.case = TRUE, perl = TRUE
  )
}

.tuik_check_response <- function(resp, expected = c("xml", "any"), body_file = NULL) {
  expected <- match.arg(expected)
  httr::stop_for_status(resp)

  ct <- httr::headers(resp)[["content-type"]] %||% ""

  if (expected == "xml" && !grepl("xml", ct, ignore.case = TRUE)) {
    txt <- ""
    if (!is.null(body_file) && file.exists(body_file)) {
      txt <- paste(readLines(body_file, warn = FALSE, n = 40), collapse = "\n")
    } else {
      txt <- tryCatch(
        httr::content(resp, as = "text", encoding = "UTF-8"),
        error = function(e) ""
      )
    }

    if (.tuik_is_html_error_text(txt)) {
      stop("TUIK returned an HTML 404/error page instead of SDMX XML.")
    }
    stop("TUIK did not return XML. Content-Type: ", ct)
  }

  invisible(resp)
}

# ---- 1) Token ---------------------------------------------------
get_tuik_token <- function(api_key, timeout_sec = 30) {
  resp <- httr::POST(
    .tuik_token_url,
    body = list(
      grant_type = "password",
      client_id = "nsi-ws-consumer",
      api_key = api_key
    ),
    encode = "form",
    httr::timeout(timeout_sec)
  )

  httr::stop_for_status(resp)
  httr::content(resp, as = "parsed")$access_token
}

# Older name retained.
tuik_token <- get_tuik_token

# ---- 2) Generic XML downloader ---------------------------------
tuik_get_xml <- function(url, token, query = list(), timeout_sec = 120,
                         print_response = TRUE) {
  tmp <- tempfile(fileext = ".xml")
  on.exit(unlink(tmp), add = TRUE)

  resp <- httr::GET(
    url,
    httr::add_headers(
      Authorization = paste("Bearer", token),
      Accept = "application/xml"
    ),
    query = query,
    httr::write_disk(tmp, overwrite = TRUE),
    httr::timeout(timeout_sec),
    httr::config(connecttimeout = 20)
  )

  if (isTRUE(print_response)) print(resp)
  .tuik_check_response(resp, expected = "xml", body_file = tmp)
  xml2::read_xml(tmp)
}

# ---- 3) Dataflows / search / versions --------------------------
tuik_dataflows <- function(token, refresh = FALSE, timeout_sec = 120) {
  cache_key <- "dataflows"
  if (!isTRUE(refresh)) {
    cached <- .tuik_cache_get(cache_key)
    if (!is.null(cached)) return(cached)
  }

  x <- tuik_get_xml(
    paste0(.tuik_base_url, "/dataflow/TR/all"),
    token,
    timeout_sec = timeout_sec
  )
  nodes <- xml2::xml_find_all(x, "//*[local-name()='Dataflow']")

  out <- data.frame(
    dataflow = xml2::xml_attr(nodes, "id"),
    agency = xml2::xml_attr(nodes, "agencyID"),
    version = xml2::xml_attr(nodes, "version"),
    name_tr = purrr::map_chr(nodes, function(node) {
      z <- xml2::xml_find_first(node, ".//*[local-name()='Name' and @xml:lang='tr']")
      if (inherits(z, "xml_missing")) NA_character_ else xml2::xml_text(z)
    }),
    name_en = purrr::map_chr(nodes, function(node) {
      z <- xml2::xml_find_first(node, ".//*[local-name()='Name' and @xml:lang='en']")
      if (inherits(z, "xml_missing")) NA_character_ else xml2::xml_text(z)
    }),
    stringsAsFactors = FALSE
  )

  .tuik_cache_set(cache_key, out)
  out
}

tuik_search <- function(keyword, token) {
  flows <- tuik_dataflows(token)
  kw <- tolower(keyword)

  flows |>
    dplyr::filter(
      stringr::str_detect(tolower(.data$dataflow), stringr::fixed(kw)) |
        stringr::str_detect(tolower(dplyr::coalesce(.data$name_tr, "")), stringr::fixed(kw)) |
        stringr::str_detect(tolower(dplyr::coalesce(.data$name_en, "")), stringr::fixed(kw))
    )
}

tuik_resolve_version <- function(dataflow, token, version = "latest") {
  if (!is.null(version) && length(version) > 0 && nzchar(version[1]) && version[1] != "latest") {
    return(version[1])
  }

  flows <- tuik_dataflows(token)
  hit <- flows |> dplyr::filter(.data$dataflow == !!dataflow)
  if (nrow(hit) == 0) stop("Dataflow not found: ", dataflow)

  ord <- tryCatch(
    order(utils::numeric_version(hit$version)),
    error = function(e) order(hit$version)
  )
  hit$version[ord][length(ord)]
}

# ---- 4) Dataflow / DSD metadata --------------------------------
tuik_dataflow_info <- function(dataflow, version = "latest", token,
                               timeout_sec = 120) {
  version <- tuik_resolve_version(dataflow, token, version)
  cache_key <- paste("dataflow_info", dataflow, version, sep = "::")
  cached <- .tuik_cache_get(cache_key)
  if (!is.null(cached)) return(cached)

  x <- tuik_get_xml(
    paste0(.tuik_base_url, "/dataflow/TR/", dataflow, "/", version),
    token,
    timeout_sec = timeout_sec
  )

  df_node <- xml2::xml_find_first(x, "//*[local-name()='Dataflow']")
  ref_node <- xml2::xml_find_first(df_node, ".//*[local-name()='Ref']")

  get_name <- function(lang) {
    z <- xml2::xml_find_first(
      df_node,
      paste0(".//*[local-name()='Name' and @xml:lang='", lang, "']")
    )
    if (inherits(z, "xml_missing")) NA_character_ else xml2::xml_text(z)
  }

  out <- data.frame(
    dataflow = xml2::xml_attr(df_node, "id"),
    dataflow_version = xml2::xml_attr(df_node, "version"),
    name_tr = get_name("tr"),
    name_en = get_name("en"),
    dsd_id = xml2::xml_attr(ref_node, "id"),
    dsd_version = xml2::xml_attr(ref_node, "version"),
    dsd_agency = xml2::xml_attr(ref_node, "agencyID"),
    stringsAsFactors = FALSE
  )

  .tuik_cache_set(cache_key, out)
  out
}

# Parse all codelists already included in a references=children response.
.tuik_parse_codelists <- function(x) {
  nodes <- xml2::xml_find_all(x, "//*[local-name()='Codelist']")
  if (length(nodes) == 0) return(list())

  out <- lapply(nodes, function(cl_node) {
    cl_id <- xml2::xml_attr(cl_node, "id")
    cl_version <- xml2::xml_attr(cl_node, "version")
    codes <- xml2::xml_find_all(cl_node, "./*[local-name()='Code']")

    tbl <- data.frame(
      codelist_id = cl_id,
      codelist_version = cl_version,
      code = xml2::xml_attr(codes, "id"),
      name_tr = purrr::map_chr(codes, function(node) {
        z <- xml2::xml_find_first(node, "./*[local-name()='Name' and @xml:lang='tr']")
        if (inherits(z, "xml_missing")) NA_character_ else xml2::xml_text(z)
      }),
      name_en = purrr::map_chr(codes, function(node) {
        z <- xml2::xml_find_first(node, "./*[local-name()='Name' and @xml:lang='en']")
        if (inherits(z, "xml_missing")) NA_character_ else xml2::xml_text(z)
      }),
      stringsAsFactors = FALSE
    )

    key <- paste(cl_id, cl_version, sep = "::")
    list(key = key, value = tbl)
  })

  stats::setNames(
    lapply(out, `[[`, "value"),
    vapply(out, `[[`, character(1), "key")
  )
}

# One DSD request supplies both dimension order and (when TUIK includes them)
# the referenced codelists. Results are cached for the session.
.tuik_dsd_bundle <- function(dataflow, version = "latest", token,
                             timeout_sec = 180, refresh = FALSE) {
  info <- tuik_dataflow_info(dataflow, version, token, timeout_sec = timeout_sec)
  cache_key <- paste("dsd_bundle", dataflow, info$dataflow_version,
                     info$dsd_id, info$dsd_version, sep = "::")

  if (!isTRUE(refresh)) {
    cached <- .tuik_cache_get(cache_key)
    if (!is.null(cached)) return(cached)
  }

  url <- paste0(
    .tuik_base_url, "/datastructure/TR/",
    info$dsd_id, "/", info$dsd_version,
    "?references=children"
  )
  x <- tuik_get_xml(url, token, timeout_sec = timeout_sec)

  dims <- xml2::xml_find_all(
    x,
    "//*[local-name()='DataStructure']//*[local-name()='DimensionList']/*[local-name()='Dimension' or local-name()='TimeDimension']"
  )

  dim_tbl <- data.frame(
    position = seq_along(dims),
    dimension_id = xml2::xml_attr(dims, "id"),
    codelist_id = purrr::map_chr(dims, function(node) {
      ref <- xml2::xml_find_first(
        node,
        ".//*[local-name()='LocalRepresentation']//*[local-name()='Ref']"
      )
      val <- xml2::xml_attr(ref, "id")
      if (is.na(val)) NA_character_ else val
    }),
    codelist_version = purrr::map_chr(dims, function(node) {
      ref <- xml2::xml_find_first(
        node,
        ".//*[local-name()='LocalRepresentation']//*[local-name()='Ref']"
      )
      val <- xml2::xml_attr(ref, "version")
      if (is.na(val)) NA_character_ else val
    }),
    stringsAsFactors = FALSE
  )

  codelists <- .tuik_parse_codelists(x)

  # Also seed the ordinary codelist cache so later tuik_codelist() calls do
  # not need a second HTTP request when the list was bundled in the DSD.
  if (length(codelists) > 0) {
    for (nm in names(codelists)) {
      .tuik_cache_set(paste0("codelist::", nm), codelists[[nm]])
    }
  }

  out <- list(info = info, dimensions = dim_tbl, codelists = codelists)
  .tuik_cache_set(cache_key, out)
  .tuik_cache_set(
    paste("dimensions", dataflow, info$dataflow_version, info$dsd_version, sep = "::"),
    dim_tbl
  )
  out
}

tuik_dimensions <- function(dataflow, version = "latest", token,
                            timeout_sec = 180) {
  info <- tuik_dataflow_info(dataflow, version, token, timeout_sec = timeout_sec)
  cache_key <- paste("dimensions", dataflow, info$dataflow_version,
                     info$dsd_version, sep = "::")
  cached <- .tuik_cache_get(cache_key)
  if (!is.null(cached)) return(cached)

  .tuik_dsd_bundle(dataflow, info$dataflow_version, token,
                   timeout_sec = timeout_sec)$dimensions
}

# ---- 5) Codelists ----------------------------------------------
tuik_codelist <- function(codelist_id, version, token, timeout_sec = 120,
                          refresh = FALSE) {
  cache_key <- paste("codelist", codelist_id, version, sep = "::")
  if (!isTRUE(refresh)) {
    cached <- .tuik_cache_get(cache_key)
    if (!is.null(cached)) return(cached)
  }

  x <- tuik_get_xml(
    paste0(.tuik_base_url, "/codelist/TR/", codelist_id, "/", version),
    token,
    timeout_sec = timeout_sec
  )
  codes <- xml2::xml_find_all(x, "//*[local-name()='Codelist']/*[local-name()='Code']")

  out <- data.frame(
    codelist_id = codelist_id,
    codelist_version = version,
    code = xml2::xml_attr(codes, "id"),
    name_tr = purrr::map_chr(codes, function(node) {
      z <- xml2::xml_find_first(node, "./*[local-name()='Name' and @xml:lang='tr']")
      if (inherits(z, "xml_missing")) NA_character_ else xml2::xml_text(z)
    }),
    name_en = purrr::map_chr(codes, function(node) {
      z <- xml2::xml_find_first(node, "./*[local-name()='Name' and @xml:lang='en']")
      if (inherits(z, "xml_missing")) NA_character_ else xml2::xml_text(z)
    }),
    stringsAsFactors = FALSE
  )

  .tuik_cache_set(cache_key, out)
  out
}

# Return a codelist from the DSD bundle only. No fallback HTTP request.
.tuik_bundle_codelist <- function(bundle, codelist_id, codelist_version) {
  if (is.na(codelist_id) || is.na(codelist_version)) return(NULL)
  key <- paste(codelist_id, codelist_version, sep = "::")
  bundle$codelists[[key]] %||% NULL
}

tuik_structure <- function(dataflow, version = "latest", token) {
  bundle <- .tuik_dsd_bundle(dataflow, version, token)
  list(
    dimensions = bundle$dimensions,
    codelists = bundle$codelists
  )
}

# ---- 6) Generic data download ----------------------------------
tuik_build_key <- function(...) paste(..., sep = ".")

tuik_sdmx_download <- function(dataflow,
                               version = "latest",
                               key = NULL,
                               startPeriod = NULL,
                               endPeriod = NULL,
                               format = NULL,
                               detail = NULL,
                               dimensionAtObservation = NULL,
                               token,
                               timeout_sec = 45,
                               print_response = TRUE,
                               retries = 2) {
  version <- tuik_resolve_version(dataflow, token, version)
  url <- paste0(.tuik_base_url, "/data/TR,", dataflow, ",", version)
  if (!is.null(key) && length(key) > 0 && nzchar(key[1])) {
    url <- paste0(url, "/", key[1])
  }

  query <- list()
  if (!is.null(startPeriod)) query$startPeriod <- startPeriod
  if (!is.null(endPeriod)) query$endPeriod <- endPeriod
  if (!is.null(format)) query$format <- format
  if (!is.null(detail)) query$detail <- detail
  if (!is.null(dimensionAtObservation)) {
    query$dimensionAtObservation <- dimensionAtObservation
  }

  tmp <- tempfile(fileext = ".xml")
  on.exit(unlink(tmp), add = TRUE)

  last_error <- NULL
  resp <- NULL

  for (attempt in seq_len(retries + 1L)) {
    resp <- tryCatch(
      httr::GET(
        url,
        httr::add_headers(
          Authorization = paste("Bearer", token),
          Accept = "application/xml",
          Connection = "close"
        ),
        query = query,
        httr::write_disk(tmp, overwrite = TRUE),
        httr::timeout(timeout_sec),
        httr::config(
          connecttimeout = 20,
          fresh_connect = TRUE,
          forbid_reuse = TRUE
        )
      ),
      error = function(e) e
    )

    if (!inherits(resp, "error")) {
      status <- httr::status_code(resp)
      if (!(status %in% c(429, 500, 502, 503, 504))) break
      last_error <- paste0("HTTP ", status)
    } else {
      last_error <- conditionMessage(resp)
    }

    if (attempt <= retries) {
      wait <- c(1, 3, 6)[min(attempt, 3)]
      message("TUIK request failed temporarily; retrying in ", wait, " second(s)...")
      Sys.sleep(wait)
    }
  }

  if (inherits(resp, "error")) stop(last_error)
  if (isTRUE(print_response)) print(resp)
  .tuik_check_response(resp, expected = "xml", body_file = tmp)
  #readsdmx::read_sdmx(tmp)
  message("About to parse XML...")
  
  t0 <- Sys.time()
  
  out <- readsdmx::read_sdmx(tmp)
  
  message(
    "Parsing took ",
    round(as.numeric(difftime(Sys.time(), t0, units = "secs")), 2),
    " sec"
  )
  
  out
}

# =================================================================
# Probe-based actual metadata
# =================================================================

.tuik_year_from_period <- function(x) {
  if (is.null(x) || length(x) == 0 || is.na(x[1])) return(NA_character_)
  z <- regmatches(as.character(x[1]), regexpr("[0-9]{4}", as.character(x[1])))
  if (!length(z) || !nzchar(z)) NA_character_ else z
}

.tuik_probe_candidates <- function(probe_year = NULL, preferred_year = NULL,
                                   lookback = 5) {
  if (!is.null(probe_year) && length(probe_year) > 0) {
    return(as.character(probe_year))
  }

  current <- as.integer(format(Sys.Date(), "%Y"))
  preferred <- suppressWarnings(as.integer(preferred_year))
  first <- if (length(preferred) == 0 || is.na(preferred[1])) current else preferred[1]

  unique(as.character(c(
    first,
    current,
    seq(current - 1L, current - lookback, by = -1L)
  )))
}

.tuik_probe_xml <- function(dataflow,
                            version = "latest",
                            token,
                            probe_year = NULL,
                            preferred_year = NULL,
                            timeout_sec = 30,
                            lookback = 5,
                            print_response = FALSE,
                            refresh = FALSE,
                            retries = 1) {
  version <- tuik_resolve_version(dataflow, token, version)
  url <- paste0(.tuik_base_url, "/data/TR,", dataflow, ",", version)
  candidates <- .tuik_probe_candidates(probe_year, preferred_year, lookback)
  last_problem <- NULL

  for (yr in candidates) {
    cache_key <- paste("probe", dataflow, version, yr, sep = "::")

    if (!isTRUE(refresh)) {
      cached <- .tuik_cache_get(cache_key)
      if (!is.null(cached)) return(cached)
    }

    tmp <- tempfile(fileext = ".xml")
    resp <- NULL

    for (attempt in seq_len(retries + 1L)) {
      resp <- tryCatch(
        httr::GET(
          url,
          httr::add_headers(
            Authorization = paste("Bearer", token),
            Accept = "application/xml"
          ),
          query = list(startPeriod = yr, endPeriod = yr),
          httr::write_disk(tmp, overwrite = TRUE),
          httr::timeout(timeout_sec),
          httr::config(connecttimeout = 20)
        ),
        error = function(e) e
      )

      if (!inherits(resp, "error")) {
        status <- httr::status_code(resp)
        if (!(status %in% c(429, 500, 502, 503, 504))) break
        last_problem <- paste0("HTTP ", status)
      } else {
        last_problem <- conditionMessage(resp)
      }

      if (attempt <= retries) {
        wait <- c(1, 3, 6)[min(attempt, 3)]
        message("TUIK probe failed temporarily; retrying in ", wait, " second(s)...")
        Sys.sleep(wait)
      }
    }

    # A transport timeout/server failure is not evidence that the year has no
    # data. Stop here instead of trying 5 more years and appearing to hang.
    if (inherits(resp, "error")) {
      unlink(tmp)
      stop("TUIK probe failed for ", dataflow, " (", yr, "): ", last_problem)
    }

    if (isTRUE(print_response)) print(resp)

    ok <- tryCatch({
      .tuik_check_response(resp, expected = "xml", body_file = tmp)
      TRUE
    }, error = function(e) {
      last_problem <<- conditionMessage(e)
      FALSE
    })

    if (!ok) {
      unlink(tmp)
      # HTTP/service errors should not trigger a multi-year retry loop.
      stop("TUIK probe failed for ", dataflow, " (", yr, "): ", last_problem)
    }

    x <- tryCatch(xml2::read_xml(tmp), error = function(e) NULL)
    unlink(tmp)
    if (is.null(x)) {
      last_problem <- "Could not parse probe XML."
      next
    }

    series_nodes <- xml2::xml_find_all(x, "//*[local-name()='Series']")
    if (length(series_nodes) > 0) {
      out <- list(
        dataflow = dataflow,
        version = version,
        probe_year = yr,
        xml = x,
        series_nodes = series_nodes
      )
      .tuik_cache_set(cache_key, out)
      return(out)
    }

    # Only a valid XML response containing no series causes us to try an
    # earlier year.
    last_problem <- paste0("No series in ", yr)
  }

  stop(
    "No series found in probe request for dataflow ", dataflow,
    ". Tried year(s): ", paste(candidates, collapse = ", "),
    if (!is.null(last_problem)) paste0(". Last problem: ", last_problem) else ""
  )
}

.tuik_series_keys_from_nodes <- function(series_nodes) {
  purrr::map_dfr(seq_along(series_nodes), function(i) {
    vals <- xml2::xml_find_all(
      series_nodes[[i]],
      "./*[local-name()='SeriesKey']/*[local-name()='Value']"
    )

    data.frame(
      series_id = i,
      position = seq_along(vals),
      dimension_id = xml2::xml_attr(vals, "id"),
      code = xml2::xml_attr(vals, "value"),
      stringsAsFactors = FALSE
    )
  })
}

# Compatibility name: now probe-based rather than full detail=nodata.
tuik_series_keys_xml <- function(dataflow, version = "latest", token,
                                 probe_year = NULL, timeout_sec = 60) {
  probe <- .tuik_probe_xml(
    dataflow = dataflow,
    version = version,
    token = token,
    probe_year = probe_year,
    timeout_sec = timeout_sec
  )
  out <- .tuik_series_keys_from_nodes(probe$series_nodes)
  attr(out, "probe_year") <- probe$probe_year
  attr(out, "version") <- probe$version
  out
}

# Actual values from a probe year, enriched with codelist explanations.
# Only values that actually occur in the probe are returned.
tuik_meta_actual <- function(dataflow,
                             version = "latest",
                             token,
                             probe_year = NULL,
                             timeout_sec = 60,
                             label_language = c("tr", "en")) {
  label_language <- match.arg(label_language)
  version <- tuik_resolve_version(dataflow, token, version)

  probe <- .tuik_probe_xml(
    dataflow = dataflow,
    version = version,
    token = token,
    probe_year = probe_year,
    timeout_sec = timeout_sec
  )
  keys <- .tuik_series_keys_from_nodes(probe$series_nodes)

  # One cached DSD request supplies codelist references and usually all child
  # codelists. We do NOT loop over remote codelist endpoints here.
  bundle <- tryCatch(
    .tuik_dsd_bundle(dataflow, version, token, timeout_sec = max(timeout_sec, 120)),
    error = function(e) NULL
  )

  first_series <- keys |>
    dplyr::filter(.data$series_id == min(.data$series_id)) |>
    dplyr::arrange(.data$position) |>
    dplyr::select(.data$position, .data$dimension_id)

  dims <- if (!is.null(bundle)) bundle$dimensions else first_series |>
    dplyr::mutate(codelist_id = NA_character_, codelist_version = NA_character_)

  # Keep only actual SeriesKey dimensions (TIME_PERIOD is not in SeriesKey).
  dims <- dims |>
    dplyr::filter(.data$dimension_id %in% first_series$dimension_id) |>
    dplyr::arrange(.data$position)

  out_list <- lapply(seq_len(nrow(dims)), function(i) {
    d <- dims[i, ]
    vals <- keys |>
      dplyr::filter(.data$dimension_id == d$dimension_id) |>
      dplyr::distinct(.data$code) |>
      dplyr::arrange(.data$code)

    cl <- NULL
    if (!is.null(bundle)) {
      cl <- .tuik_bundle_codelist(bundle, d$codelist_id, d$codelist_version)
    }

    if (!is.null(cl) && nrow(cl) > 0) {
      vals <- vals |>
        dplyr::left_join(
          cl |> dplyr::select(.data$code, .data$name_tr, .data$name_en),
          by = "code"
        )
    } else {
      vals$name_tr <- NA_character_
      vals$name_en <- NA_character_
    }

    vals <- vals |>
      dplyr::mutate(
        name = if (label_language == "tr") {
          dplyr::coalesce(.data$name_tr, .data$name_en, .data$code)
        } else {
          dplyr::coalesce(.data$name_en, .data$name_tr, .data$code)
        }
      ) |>
      dplyr::select(.data$code, .data$name, .data$name_tr, .data$name_en)

    nvals <- nrow(vals)
    data.frame(
      position = d$position,
      dimension_id = d$dimension_id,
      codelist_id = d$codelist_id,
      codelist_version = d$codelist_version,
      value_count = nvals,
      single_value = nvals == 1,
      fixed_code = if (nvals == 1) vals$code[1] else NA_character_,
      fixed_name = if (nvals == 1) vals$name[1] else NA_character_,
      fixed_name_tr = if (nvals == 1) vals$name_tr[1] else NA_character_,
      fixed_name_en = if (nvals == 1) vals$name_en[1] else NA_character_,
      values = I(list(vals)),
      stringsAsFactors = FALSE
    )
  })

  out <- dplyr::bind_rows(out_list)

  list(
    dataflow = dataflow,
    version = version,
    probe_year = probe$probe_year,
    label_language = label_language,
    filterable_dimensions = out |> dplyr::filter(!.data$single_value),
    fixed_dimensions = out |> dplyr::filter(.data$single_value),
    raw = out,
    series_keys = keys
  )
}

# Return actual probe values plus their explanations.
tuik_meta_values <- function(meta, dimension_id) {
  hit <- meta$raw |> dplyr::filter(.data$dimension_id == !!dimension_id)
  if (nrow(hit) == 0) stop("Unknown dimension: ", dimension_id)
  hit$values[[1]]
}

# Search actual codes and labels.
tuik_meta_find_actual <- function(meta, pattern) {
  purrr::map_dfr(seq_len(nrow(meta$raw)), function(i) {
    vals <- meta$raw$values[[i]]
    vals |>
      dplyr::filter(
        grepl(
          pattern,
          paste(.data$code, .data$name, .data$name_tr, .data$name_en),
          ignore.case = TRUE
        )
      ) |>
      dplyr::mutate(
        dimension_id = meta$raw$dimension_id[i],
        position = meta$raw$position[i],
        .before = 1
      )
  })
}

# =================================================================
# Full-key discovery and '+' multi-series support
# =================================================================

.tuik_normalize_filter_value <- function(x) {
  x <- as.character(x)
  x <- unlist(strsplit(x, "+", fixed = TRUE), use.names = FALSE)
  x <- trimws(x)
  unique(x[nzchar(x)])
}

.tuik_normalize_filters <- function(filters) {
  if (length(filters) == 0) return(filters)
  out <- lapply(filters, .tuik_normalize_filter_value)
  if (is.null(names(out)) || any(!nzchar(names(out)))) {
    stop("All filters must be named by dimension_id.")
  }
  out
}

.tuik_key_table_from_series <- function(series_node) {
  vals <- xml2::xml_find_all(
    series_node,
    "./*[local-name()='SeriesKey']/*[local-name()='Value']"
  )
  data.frame(
    dimension_id = xml2::xml_attr(vals, "id"),
    value = xml2::xml_attr(vals, "value"),
    stringsAsFactors = FALSE
  )
}

.tuik_series_wide <- function(series_nodes) {
  rows <- lapply(seq_along(series_nodes), function(i) {
    tbl <- .tuik_key_table_from_series(series_nodes[[i]])
    x <- stats::setNames(tbl$value, tbl$dimension_id)
    data.frame(series_index = i, as.list(x), check.names = FALSE,
               stringsAsFactors = FALSE)
  })
  dplyr::bind_rows(rows)
}

.tuik_match_series <- function(series_nodes, filters) {
  filters <- .tuik_normalize_filters(filters)
  if (length(filters) == 0) return(series_nodes)

  purrr::keep(series_nodes, function(s) {
    tbl <- .tuik_key_table_from_series(s)
    series_values <- stats::setNames(tbl$value, tbl$dimension_id)

    all(vapply(names(filters), function(nm) {
      nm %in% names(series_values) && series_values[[nm]] %in% filters[[nm]]
    }, logical(1)))
  })
}

# Construct one complete SDMX key from all matching series. Requested values
# may vary and are joined with '+'. Unrequested dimensions must resolve to one
# value after optional latest-release selection.
.tuik_combined_key_from_matches <- function(matches,
                                            filters,
                                            prefer_latest_release = TRUE) {
  filters <- .tuik_normalize_filters(filters)
  if (length(matches) == 0) stop("No matching series.")

  wide <- .tuik_series_wide(matches)
  dims <- setdiff(names(wide), "series_index")

  # If YAYIM_DONEMI was not explicitly requested, use the latest publication
  # vintage when it is the source of duplicate otherwise-equivalent series.
  if (
    isTRUE(prefer_latest_release) &&
      "YAYIM_DONEMI" %in% dims &&
      !"YAYIM_DONEMI" %in% names(filters)
  ) {
    latest_release <- max(wide$YAYIM_DONEMI, na.rm = TRUE)
    wide <- wide[wide$YAYIM_DONEMI == latest_release, , drop = FALSE]
  }

  # Every requested value must actually exist among the selected probe series.
  for (nm in names(filters)) {
    available <- unique(as.character(wide[[nm]]))
    missing <- setdiff(filters[[nm]], available)
    if (length(missing) > 0) {
      stop(
        "Requested value(s) not found for ", nm, " in the selected probe: ",
        paste(missing, collapse = ", ")
      )
    }
  }

  key_parts <- character(length(dims))
  names(key_parts) <- dims

  for (nm in dims) {
    observed <- unique(as.character(wide[[nm]]))

    if (nm %in% names(filters)) {
      # Preserve the user's requested order, but only after validation above.
      key_parts[nm] <- paste(filters[[nm]], collapse = "+")
    } else if (length(observed) == 1) {
      key_parts[nm] <- observed
    } else {
      stop(
        "More than one series matches the requested filters, and dimension '",
        nm, "' still varies (", paste(observed, collapse = ", "), "). ",
        "Add this dimension to filters."
      )
    }
  }

  list(
    key = paste(key_parts, collapse = "."),
    key_parts = key_parts,
    matched_series = nrow(wide),
    matched_table = wide
  )
}

tuik_find_full_key <- function(dataflow,
                               filters,
                               probe_year = NULL,
                               version = "latest",
                               token,
                               timeout_sec = 60,
                               preferred_year = NULL,
                               prefer_latest_release = TRUE) {
  version <- tuik_resolve_version(dataflow, token, version)
  filters <- .tuik_normalize_filters(filters)

  years <- .tuik_probe_candidates(
    probe_year = probe_year,
    preferred_year = preferred_year,
    lookback = 5
  )

  selected_probe <- NULL
  matches <- list()

  for (yr in years) {
    probe <- tryCatch(
      .tuik_probe_xml(
        dataflow = dataflow,
        version = version,
        token = token,
        probe_year = yr,
        timeout_sec = timeout_sec
      ),
      error = function(e) e
    )

    if (inherits(probe, "error")) {
      msg <- conditionMessage(probe)
      if (grepl("No series found in probe request", msg, fixed = TRUE)) {
        next
      }
      stop(msg)
    }

    first_tbl <- .tuik_key_table_from_series(probe$series_nodes[[1]])
    unknown <- setdiff(names(filters), first_tbl$dimension_id)
    if (length(unknown) > 0) {
      stop("Unknown filter dimension(s): ", paste(unknown, collapse = ", "))
    }

    these_matches <- .tuik_match_series(probe$series_nodes, filters)
    if (length(these_matches) > 0) {
      selected_probe <- probe
      matches <- these_matches
      break
    }
  }

  if (is.null(selected_probe)) {
    stop(
      "No series matching the requested filters in probe year(s): ",
      paste(years, collapse = ", "),
      ". Try an explicit probe_year or inspect tuik_meta_actual()."
    )
  }

  combined <- .tuik_combined_key_from_matches(
    matches,
    filters,
    prefer_latest_release = prefer_latest_release
  )

  key_table <- data.frame(
    dimension_id = names(combined$key_parts),
    value = unname(combined$key_parts),
    stringsAsFactors = FALSE
  )

  message("Probe year: ", selected_probe$probe_year)
  message("Matching series used: ", combined$matched_series)
  message("Full SDMX key: ", combined$key)

  list(
    dataflow = dataflow,
    version = version,
    probe_year = selected_probe$probe_year,
    key = combined$key,
    dimensions = key_table,
    matched_series = combined$matched_series,
    matched_table = combined$matched_table
  )
}

# ---- 7) Main named-filter downloader ---------------------------
tuik_cek2 <- function(dataflow,
                      filters = list(),
                      startPeriod = NULL,
                      endPeriod = NULL,
                      version = "latest",
                      token,
                      detail = NULL,
                      dimensionAtObservation = NULL,
                      probe_year = NULL,
                      timeout_sec = 180,
                      probe_timeout_sec = 30,
                      retries = 2,
                      prefer_latest_release = TRUE) {
  preferred_year <- .tuik_year_from_period(endPeriod)

  key_info <- tuik_find_full_key(
    dataflow = dataflow,
    filters = filters,
    probe_year = probe_year,
    preferred_year = preferred_year,
    version = version,
    token = token,
    timeout_sec = probe_timeout_sec,
    prefer_latest_release = prefer_latest_release
  )

  message("Using full SDMX key: ", key_info$key)

  tuik_sdmx_download(
    dataflow = dataflow,
    version = key_info$version,
    key = key_info$key,
    startPeriod = startPeriod,
    endPeriod = endPeriod,
    detail = detail,
    dimensionAtObservation = dimensionAtObservation,
    token = token,
    timeout_sec = timeout_sec,
    retries = retries
  )
}

# Existing name retained; now routes to the same robust implementation.
tuik_cek <- function(dataflow,
                     filters = list(),
                     startPeriod = NULL,
                     endPeriod = NULL,
                     version = "latest",
                     token,
                     detail = NULL,
                     dimensionAtObservation = NULL,
                     match_by = "both",
                     probe_year = NULL,
                     timeout_sec = 180,
                     probe_timeout_sec = 30,
                     retries = 2,
                     prefer_latest_release = TRUE) {
  if (!identical(match_by, "both")) {
    warning("match_by is retained for compatibility; probe-based matching uses exact codes.")
  }

  tuik_cek2(
    dataflow = dataflow,
    filters = filters,
    startPeriod = startPeriod,
    endPeriod = endPeriod,
    version = version,
    token = token,
    detail = detail,
    dimensionAtObservation = dimensionAtObservation,
    probe_year = probe_year,
    timeout_sec = timeout_sec,
    probe_timeout_sec = probe_timeout_sec,
    retries = retries,
    prefer_latest_release = prefer_latest_release
  )
}

# Alias retained from the update/debugging process.
tuik_cek3 <- tuik_cek2

# =================================================================
# Reference-metadata compatibility helpers
# =================================================================

# Disabled intentionally: the old full detail=nodata request was the source of
# the long-running behaviour.
tuik_nodata_json <- function(dataflow, version = "latest", token, ...) {
  stop(
    "tuik_nodata_json() is disabled because full detail=nodata requests can be very slow. ",
    "Use tuik_meta_actual() for actual probe values."
  )
}

# Reference metadata from DSD/codelists. Unlike tuik_meta_actual(), this can
# include codes defined in the codelist but not used in the current dataset.
tuik_meta_xml <- function(dataflow,
                          version = "latest",
                          token,
                          include_fixed = TRUE) {
  version <- tuik_resolve_version(dataflow, token, version)
  bundle <- .tuik_dsd_bundle(dataflow, version, token)
  dims <- bundle$dimensions

  meta <- purrr::pmap_dfr(
    dims,
    function(position, dimension_id, codelist_id, codelist_version, ...) {
      cl <- .tuik_bundle_codelist(bundle, codelist_id, codelist_version)
      if (is.null(cl)) {
        vals <- data.frame(
          code = character(), name = character(),
          name_tr = character(), name_en = character(),
          stringsAsFactors = FALSE
        )
      } else {
        vals <- cl |>
          dplyr::transmute(
            code = .data$code,
            name = dplyr::coalesce(.data$name_tr, .data$name_en, .data$code),
            name_tr = .data$name_tr,
            name_en = .data$name_en
          )
      }

      data.frame(
        dataflow = dataflow,
        version = version,
        position = position - 1L,
        dimension_id = dimension_id,
        dimension_name = dimension_id,
        codelist_id = codelist_id,
        codelist_version = codelist_version,
        type = ifelse(dimension_id == "TIME_PERIOD", "observation", "series"),
        value_count = nrow(vals),
        single_value = nrow(vals) <= 1,
        values = I(list(vals)),
        stringsAsFactors = FALSE
      )
    }
  ) |>
    dplyr::arrange(.data$type != "series", .data$position)

  if (!include_fixed) meta <- meta |> dplyr::filter(!.data$single_value)
  meta
}

tuik_meta <- function(dataflow, version = "latest", token, include_fixed = TRUE) {
  tuik_meta_xml(dataflow, version, token, include_fixed = include_fixed)
}

tuik_meta_find <- function(meta, pattern) {
  purrr::map_dfr(seq_len(nrow(meta)), function(i) {
    vals <- meta$values[[i]]
    vals |>
      dplyr::filter(
        grepl(pattern, paste(.data$code, .data$name, .data$name_tr, .data$name_en),
              ignore.case = TRUE)
      ) |>
      dplyr::mutate(
        dimension_id = meta$dimension_id[i],
        dimension_name = meta$dimension_name[i],
        position = meta$position[i],
        .before = 1
      )
  })
}

tuik_meta_print <- function(dataflow,
                            version = "latest",
                            token,
                            max_values = 25,
                            search = NULL) {
  meta <- tuik_meta(dataflow, version, token, include_fixed = TRUE)

  cat("\nDataflow:", dataflow, "\n")
  cat("Version :", unique(meta$version), "\n")
  cat("\nDimension key order:\n")
  cat(paste(meta$dimension_id[meta$type == "series"], collapse = "."), "\n")

  for (i in seq_len(nrow(meta))) {
    row <- meta[i, ]
    if (row$type != "series") next
    vals <- row$values[[1]]

    if (!is.null(search)) {
      vals <- vals |>
        dplyr::filter(
          grepl(search, paste(.data$code, .data$name, .data$name_tr, .data$name_en),
                ignore.case = TRUE)
        )
    }

    status <- if (row$single_value) "fixed/reference" else "filterable/reference"
    cat("\n", row$position + 1, ". ", row$dimension_id,
        " [", status, ", ", row$value_count, " value(s)]\n", sep = "")
    print(utils::head(vals, max_values), row.names = FALSE)
    if (nrow(vals) > max_values) {
      cat(" ...", nrow(vals) - max_values, " more values\n", sep = "")
    }
  }

  invisible(meta)
}

# Compatibility helper for reference metadata. Supports vectors / '+' too.
tuik_key_from_filters <- function(meta,
                                  filters = list(),
                                  match_by = c("code", "name", "both"),
                                  strict = TRUE) {
  match_by <- match.arg(match_by)
  filters <- .tuik_normalize_filters(filters)

  series_meta <- meta |>
    dplyr::filter(.data$type == "series") |>
    dplyr::arrange(.data$position)

  key_parts <- rep("", nrow(series_meta))
  names(key_parts) <- series_meta$dimension_id

  for (dim_name in names(filters)) {
    if (!dim_name %in% series_meta$dimension_id) {
      stop("Unknown filter dimension: ", dim_name)
    }

    idx <- match(dim_name, series_meta$dimension_id)
    vals <- series_meta$values[[idx]]
    requested <- filters[[dim_name]]

    resolved <- purrr::map_chr(requested, function(x) {
      if (match_by %in% c("code", "both") && x %in% vals$code) return(x)

      if (match_by %in% c("name", "both")) {
        hit <- vals |>
          dplyr::filter(
            tolower(.data$name) == tolower(x) |
              tolower(dplyr::coalesce(.data$name_tr, "")) == tolower(x) |
              tolower(dplyr::coalesce(.data$name_en, "")) == tolower(x)
          )
        if (nrow(hit) == 1) return(hit$code[1])
      }

      if (strict) {
        stop("Invalid value '", x, "' for dimension ", dim_name)
      }
      x
    })

    key_parts[idx] <- paste(resolved, collapse = "+")
  }

  paste(key_parts, collapse = ".")
}

# Older summary helper retained.
tuik_meta2 <- function(dataflow,
                       version = "latest",
                       token,
                       max_values = Inf,
                       probe_year = NULL) {
  m <- tuik_meta_actual(dataflow, version, token, probe_year = probe_year)
  if (is.finite(max_values)) {
    m$filterable_dimensions$values <- purrr::map(
      m$filterable_dimensions$values,
      ~ utils::head(.x, max_values)
    )
  }
  m
}

# Build a key only when all unresolved dimensions are fixed in actual metadata.
# For normal downloads, tuik_find_full_key()/tuik_cek2() are preferred.
tuik_key_from_actual_meta <- function(meta, filters = list()) {
  filters <- .tuik_normalize_filters(filters)
  dims <- meta$raw |> dplyr::arrange(.data$position)

  key_parts <- purrr::map_chr(seq_len(nrow(dims)), function(i) {
    dim_id <- dims$dimension_id[i]
    if (dim_id %in% names(filters)) return(paste(filters[[dim_id]], collapse = "+"))
    if (dims$single_value[i]) return(dims$fixed_code[i])
    ""
  })

  if (any(key_parts == "")) {
    missing <- dims$dimension_id[key_parts == ""]
    stop(
      "A complete actual key cannot be built from this metadata/filter set. ",
      "Unresolved dimension(s): ", paste(missing, collapse = ", "),
      ". Use tuik_find_full_key() or tuik_cek2()."
    )
  }

  paste(key_parts, collapse = ".")
}

# Optional explorer. Uses the cached DSD bundle rather than downloading each
# codelist separately.
tuik_explore <- function(dataflow,
                         version = "latest",
                         token,
                         max_codes = 30,
                         search = NULL) {
  bundle <- .tuik_dsd_bundle(dataflow, version, token)
  info <- bundle$info
  dims <- bundle$dimensions

  cat("\nDataflow:\n  ", info$dataflow, " v", info$dataflow_version, "\n", sep = "")
  cat("  ", info$name_tr, "\n  ", info$name_en, "\n", sep = "")
  cat("\nDSD:\n  ", info$dsd_id, " v", info$dsd_version, "\n", sep = "")

  out <- list()
  for (i in seq_len(nrow(dims))) {
    d <- dims[i, ]
    cat("\n", d$position, ". ", d$dimension_id, sep = "")
    if (!is.na(d$codelist_id)) {
      cat("  [", d$codelist_id, " v", d$codelist_version, "]", sep = "")
    }
    cat("\n")

    cl <- .tuik_bundle_codelist(bundle, d$codelist_id, d$codelist_version)
    if (is.null(cl)) {
      cat("   No bundled codelist.\n")
      next
    }

    cl_print <- cl
    if (!is.null(search)) {
      cl_print <- cl_print |>
        dplyr::filter(
          grepl(search, paste(.data$code, .data$name_tr, .data$name_en),
                ignore.case = TRUE)
        )
    }

    out[[d$dimension_id]] <- cl
    print(utils::head(cl_print, max_codes), row.names = FALSE)
    if (nrow(cl_print) > max_codes) {
      cat("   ...", nrow(cl_print) - max_codes, " more codes\n", sep = "")
    }
  }

  invisible(list(info = info, dimensions = dims, codelists = out))
}

# =================================================================
# Examples
# =================================================================
#
# api_key <- "xxxx"
# token <- get_tuik_token(api_key)
#
# dataflows <- tuik_dataflows(token)
# dimensions <- tuik_dimensions(
#   "DF_SANAYI_URETIM_ENDEKS_ANA_C",
#   version = "latest",
#   token = token
# )
# search <- tuik_search("uretim", token)
#
# m <- tuik_meta_actual(
#   "DF_SANAYI_URETIM_ENDEKS_ANA_C",
#   version = "latest",
#   token = token
# )
#
# m$filterable_dimensions[, c("position", "dimension_id", "value_count")]
# m$fixed_dimensions[, c("position", "dimension_id", "fixed_code", "fixed_name")]
#
# # Now includes descriptions:
# tuik_meta_values(m, "DEGISIM_TUR")
# tuik_meta_values(m, "FAAL_GRUP")
# tuik_meta_find_actual(m, "C23|metallic mineral|mineral|metalik olmayan")
#
# # Single-series request (existing syntax remains valid):
# df_nonmetal_mineral <- tuik_cek2(
#   dataflow = "DF_SANAYI_URETIM_ENDEKS_ANA_C",
#   filters = list(
#     ACTIVITY_NACE_REV2 = "C23",
#     SEASONAL_ADJUST = "N",
#     DEGISIM_TUR = "1",
#     FAAL_GRUP = "5"
#   ),
#   startPeriod = "2005",
#   endPeriod = "2026",
#   token = token
# )
#
# # Multiple values in one dimension -> '+' in the SDMX key:
# multi <- tuik_cek2(
#   dataflow = "DF_SANAYI_URETIM_ENDEKS_ANA_C",
#   filters = list(
#     ACTIVITY_NACE_REV2 = c("C23", "C24"),
#     SEASONAL_ADJUST = "N",
#     DEGISIM_TUR = "1",
#     FAAL_GRUP = "5"
#   ),
#   startPeriod = "2025",
#   endPeriod = "2026",
#   token = token
# )
#
# # Equivalent input is also accepted:
# # ACTIVITY_NACE_REV2 = "C23+C24"
# ================================================================
