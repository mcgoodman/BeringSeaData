# Cache per-service availability for the duration of the test run so an
# unresponsive server only pays the probe timeout once.
.service_probe_cache <- new.env(parent = emptyenv())

probe_url <- function(url, timeout = 10, connecttimeout = 5) {
  h <- curl::new_handle(
    connecttimeout = connecttimeout,
    timeout = timeout,
    followlocation = TRUE
  )
  res <- tryCatch(
    curl::curl_fetch_memory(url, handle = h),
    error = function(e) e
  )
  if (inherits(res, "error")) {
    return(list(ok = FALSE, reason = conditionMessage(res)))
  }
  if (res$status_code >= 400L || length(res$content) == 0L) {
    return(list(
      ok = FALSE,
      reason = sprintf("HTTP %s (%d bytes)", res$status_code, length(res$content))
    ))
  }
  list(ok = TRUE, content = rawToChar(res$content))
}

skip_if_service_down <- function(service, check_fn) {
  if (!exists(service, envir = .service_probe_cache, inherits = FALSE)) {
    assign(service, check_fn(), envir = .service_probe_cache)
  }
  status <- get(service, envir = .service_probe_cache, inherits = FALSE)
  if (!isTRUE(status$ok)) {
    testthat::skip(sprintf("%s unavailable: %s", service, status$reason))
  }
}

skip_if_cefi_down <- function() {
  skip_if_service_down("CEFI portal", function() {
    cefi_lists <- utils::getFromNamespace("cefi_variable_lists", "BeringSeaData")
    index_url <- cefi_lists$link[
      cefi_lists$region == "NEP" & cefi_lists$experiment == "hindcast"
    ]
    index_res <- probe_url(index_url)
    if (!index_res$ok) return(index_res)

    catalog <- tryCatch(jsonlite::fromJSON(index_res$content), error = function(e) e)
    if (inherits(catalog, "error") || length(catalog) == 0L || is.null(catalog[[1]]$cefi_opendap)) {
      return(list(ok = FALSE, reason = "unexpected CEFI catalog JSON response"))
    }

    dds_res <- probe_url(paste0(catalog[[1]]$cefi_opendap, ".dds"))
    if (!dds_res$ok) return(dds_res)

    list(ok = TRUE)
  })
}

skip_if_gap_down <- function() {
  skip_if_service_down("AFSC GAP API", function() {
    url <- "https://apps-st.fisheries.noaa.gov/ods/foss/afsc_groundfish_survey_species/?offset=0&limit=1"
    res <- probe_url(url)
    if (!res$ok) return(res)

    parsed <- tryCatch(jsonlite::fromJSON(res$content), error = function(e) e)
    if (inherits(parsed, "error") || is.null(parsed$items)) {
      return(list(ok = FALSE, reason = "unexpected AFSC GAP API JSON response"))
    }

    list(ok = TRUE)
  })
}
