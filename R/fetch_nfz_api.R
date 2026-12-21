library(httr2)
library(dplyr)
library(purrr)
library(tibble)

`%||%` <- function(x, y) if (is.null(x) || length(x) == 0) y else x

extract_path <- function(x, path) {
  cur <- x
  for (key in path) {
    if (is.null(cur) || !is.list(cur)) return(NULL)
    cur <- cur[[key]]
  }
  cur
}

empty_nfz_tibble <- function() {
  tibble(
    query_benefit = character(),
    province_code = character(),
    benefit = character(),
    provider = character(),
    place = character(),
    locality = character(),
    case = character(),
    awaiting = numeric(),
    waiting_days = numeric(),
    update_month = character(),
    latitude = numeric(),
    longitude = numeric()
  )
}

fetch_nfz_queues <- function(benefit = "kardiolog",
                             province = NULL,
                             case = 1,
                             limit = 20,
                             max_pages = Inf,
                             sleep_sec = 0.2) {
  if (limit > 20L) {
    warning("API NFZ zwraca HTTP 400 dla limit > 20; wymuszam limit = 20.")
    limit <- 20L
  }
  
  base_url <- "https://api.nfz.gov.pl/app-itl-api/queues"
  ben_clean <- if (!is.null(benefit)) trimws(as.character(benefit)) else ""
  
  fetch_page <- function(page) {
    query_params <- list(
      page = as.integer(page),
      limit = as.integer(limit),
      format = "json"
    )
    if (nzchar(ben_clean)) {
      query_params$benefit <- ben_clean
    }
    if (!is.null(province) && nzchar(as.character(province))) {
      query_params$province <- as.character(province)
    }
    if (!is.null(case) && !is.na(case)) {
      query_params$case <- as.integer(case)
    }
    
    req <- request(base_url) |>
      req_url_query(!!!query_params) |>
      req_timeout(20) |>
      req_retry(max_tries = 2, backoff = ~ 1)
    
    resp <- req_perform(req)
    resp_body_json(resp, simplifyVector = FALSE)
  }
  
  first <- fetch_page(1)
  total_count <- as.integer(first$meta$count %||% 0L)
  if (total_count == 0L || length(first$data) == 0L) {
    return(empty_nfz_tibble())
  }
  
  total_pages_api <- ceiling(total_count / limit)
  total_pages <- if (is.infinite(max_pages)) {
    total_pages_api
  } else {
    min(as.integer(max_pages), total_pages_api)
  }
  
  message(sprintf(
    "[NFZ] benefit='%s' case=%s | rekordów w API: %d | stron do pobrania: %d",
    ben_clean,
    as.character(case),
    total_count,
    total_pages
  ))
  
  extra_pages <- if (total_pages > 1L) {
    map(2:total_pages, function(p) {
      Sys.sleep(sleep_sec)
      if (p %% 5L == 0L || p == total_pages) {
        message(sprintf("  -> strona %d/%d", p, total_pages))
      }
      page_resp <- tryCatch(fetch_page(p), error = function(e) {
        warning(sprintf("Błąd na stronie %d (%s, case=%s): %s", p, ben_clean, case, e$message))
        NULL
      })
      if (is.null(page_resp)) list() else (page_resp$data %||% list())
    })
  } else {
    list()
  }
  
  records <- c(list(first$data %||% list()), extra_pages) |>
    list_flatten()
  
  if (length(records) == 0L) {
    return(empty_nfz_tibble())
  }
  
  map_dfr(records, function(row) {
    attrs <- row$attributes %||% row
    
    teryt_place <- as.character(extract_path(attrs, "teryt-place") %||% NA_character_)
    teryt_prov  <- as.character(extract_path(attrs, "teryt-provider") %||% NA_character_)
    
    prov_code <- if (!is.na(teryt_place) && nchar(teryt_place) >= 2) {
      substr(teryt_place, 1, 2)
    } else if (!is.na(teryt_prov) && nchar(teryt_prov) >= 2) {
      substr(teryt_prov, 1, 2)
    } else if (!is.null(province) && nzchar(as.character(province))) {
      as.character(province)
    } else {
      NA_character_
    }
    
    provider_stats <- extract_path(attrs, c("statistics", "provider-data"))
    awaiting_val   <- extract_path(provider_stats, "awaiting")
    avg_period_val <- extract_path(provider_stats, "average-period")
    update_val     <- extract_path(provider_stats, "update")
    case_val       <- extract_path(attrs, "case") %||% case
    
    tibble(
      query_benefit = if (nzchar(ben_clean)) ben_clean else NA_character_,
      province_code = as.character(prov_code),
      benefit       = as.character(extract_path(attrs, "benefit") %||% NA_character_),
      provider      = as.character(extract_path(attrs, "provider") %||% NA_character_),
      place         = as.character(extract_path(attrs, "place") %||% NA_character_),
      locality      = as.character(extract_path(attrs, "locality") %||% NA_character_),
      case          = as.character(case_val %||% NA_character_),
      awaiting      = suppressWarnings(as.numeric(awaiting_val %||% NA_real_)),
      waiting_days  = suppressWarnings(as.numeric(avg_period_val %||% NA_real_)),
      update_month  = as.character(update_val %||% NA_character_),
      latitude      = suppressWarnings(as.numeric(extract_path(attrs, "latitude") %||% NA_real_)),
      longitude     = suppressWarnings(as.numeric(extract_path(attrs, "longitude") %||% NA_real_))
    )
  })
}

fetch_nfz_all_cases <- function(benefit = "kardiolog",
                                province = NULL,
                                cases = c(1L, 2L),
                                limit = 20,
                                max_pages = Inf,
                                sleep_sec = 0.2) {
  dfs <- map(cases, function(cs) {
    fetch_nfz_queues(
      benefit = benefit,
      province = province,
      case = cs,
      limit = limit,
      max_pages = max_pages,
      sleep_sec = sleep_sec
    )
  })
  
  bind_rows(dfs) |>
    distinct()
}

fetch_nfz_multi_benefit <- function(benefits = c("kardiolog", "endokrynolog", "okulista", "rehabilitacja"),
                                    province = NULL,
                                    cases = c(1L, 2L),
                                    limit = 20,
                                    max_pages = Inf,
                                    sleep_sec = 0.25) {
  dfs <- map(benefits, function(ben) {
    message(sprintf("=== Pobieranie specjalizacji: %s ===", ben))
    out <- tryCatch(
      fetch_nfz_all_cases(
        benefit = ben,
        province = province,
        cases = cases,
        limit = limit,
        max_pages = max_pages,
        sleep_sec = sleep_sec
      ),
      error = function(e) {
        warning(sprintf("Nie udało się pobrać '%s': %s", ben, e$message))
        empty_nfz_tibble()
      }
    )
    if (nrow(out) > 0) {
      out <- mutate(out, query_benefit = ben)
    }
    out
  })
  
  bind_rows(dfs) |>
    distinct()
}

update_nfz_cache_multi <- function(path = "data/nfz_cache.rds",
                                   benefits = c("kardiolog", "endokrynolog", "okulista", "rehabilitacja"),
                                   merge_existing = TRUE,
                                   ...) {
  dir.create(dirname(path), showWarnings = FALSE, recursive = TRUE)
  fresh <- fetch_nfz_multi_benefit(benefits = benefits, ...)
  
  if (merge_existing && file.exists(path)) {
    old <- readRDS(path)
    if (nrow(old) > 0 && !"query_benefit" %in% names(old)) {
      old <- mutate(old, query_benefit = "kardiolog", .before = 1)
    }
    combined <- bind_rows(
      filter(old, !(query_benefit %in% benefits)),
      fresh
    ) |> distinct()
  } else {
    combined <- fresh
  }
  
  attr(combined, "fetched_at") <- Sys.time()
  saveRDS(combined, path)
  invisible(combined)
}

# Zachowuje kompatybilność z wcześniejszymi wywołaniami w app.R / konsoli
update_nfz_cache <- function(path = "data/nfz_cache.rds",
                             benefit = "kardiolog",
                             province = NULL,
                             cases = c(1L, 2L),
                             limit = 20,
                             max_pages = Inf,
                             sleep_sec = 0.2,
                             merge_existing = TRUE) {
  update_nfz_cache_multi(
    path = path,
    benefits = benefit,
    merge_existing = merge_existing,
    province = province,
    cases = cases,
    limit = limit,
    max_pages = max_pages,
    sleep_sec = sleep_sec
  )
}
