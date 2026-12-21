library(dplyr)
library(tibble)

flag_cross_benefit_records <- function(df) {
  if (nrow(df) == 0) {
    return(mutate(
      df,
      n_query_benefits = integer(),
      matched_queries = character(),
      has_multi_benefit_overlap = logical(),
      benefit_profile = character(),
      query_profile_mismatch = logical(),
      is_zero_report = logical()
    ))
  }
  
  key_cols <- intersect(c("provider", "place", "benefit", "case", "update_month"), names(df))
  
  if (length(key_cols) > 0 && "query_benefit" %in% names(df)) {
    overlap_map <- df |>
      mutate(.q = coalesce(as.character(query_benefit), "")) |>
      group_by(across(all_of(key_cols))) |>
      summarise(
        n_query_benefits = n_distinct(.q[.q != ""]),
        matched_queries = paste(sort(unique(.q[.q != ""])), collapse = ", "),
        .groups = "drop"
      )
    
    df <- df |>
      select(-any_of(c("n_query_benefits", "matched_queries", "has_multi_benefit_overlap"))) |>
      left_join(overlap_map, by = key_cols)
  } else {
    df <- df |>
      mutate(
        n_query_benefits = 1L,
        matched_queries = if ("query_benefit" %in% names(df)) coalesce(as.character(query_benefit), "") else ""
      )
  }
  
  df |>
    mutate(
      n_query_benefits = coalesce(as.integer(n_query_benefits), 1L),
      has_multi_benefit_overlap = n_query_benefits > 1L,
      benefit_profile = case_when(
        grepl("REHABILITACJA KARDIOLOGICZNA", benefit, ignore.case = TRUE) ~ "rehabilitacja_kardiologiczna",
        grepl("REHABILITACJA", benefit, ignore.case = TRUE) ~ "rehabilitacja_inna",
        grepl("KARDIOLOG", benefit, ignore.case = TRUE) ~ "kardiologia",
        grepl("OKULIST", benefit, ignore.case = TRUE) ~ "okulistyka",
        grepl("DIABETOLOG", benefit, ignore.case = TRUE) ~ "diabetologia",
        grepl("ENDOKRYNOLOG", benefit, ignore.case = TRUE) ~ "endokrynologia",
        TRUE ~ "inne"
      ),
      query_profile_mismatch = if ("query_benefit" %in% names(df)) {
        case_when(
          query_benefit == "kardiolog" & benefit_profile != "kardiologia" ~ TRUE,
          query_benefit == "rehabilitacja" & !grepl("^rehabilitacja", benefit_profile) ~ TRUE,
          query_benefit == "okulist" & benefit_profile != "okulistyka" ~ TRUE,
          query_benefit == "diabetolog" & benefit_profile != "diabetologia" ~ TRUE,
          query_benefit == "endokrynolog" & benefit_profile != "endokrynologia" ~ TRUE,
          TRUE ~ FALSE
        )
      } else {
        FALSE
      },
      is_zero_report = !is.na(waiting_days) & !is.na(awaiting) & waiting_days == 0 & awaiting == 0
    )
}

audit_nfz_data <- function(df) {
  if (nrow(df) == 0) {
    return(tibble(
      n_records = 0L,
      pct_missing_waiting_days = NA_real_,
      pct_missing_update_month = NA_real_,
      n_zero_awaiting = 0L,
      n_zero_reports = 0L,
      n_multi_benefit_overlap = 0L,
      n_profile_mismatch = 0L,
      n_distinct_providers = 0L
    ))
  }
  
  df_flagged <- flag_cross_benefit_records(df)
  
  tibble(
    n_records = nrow(df_flagged),
    pct_missing_waiting_days = round(mean(is.na(df_flagged$waiting_days)) * 100, 1),
    pct_missing_update_month = if ("update_month" %in% names(df_flagged)) {
      round(mean(is.na(df_flagged$update_month) | df_flagged$update_month == "") * 100, 1)
    } else {
      NA_real_
    },
    n_zero_awaiting = sum(df_flagged$awaiting == 0, na.rm = TRUE),
    n_zero_reports = sum(df_flagged$is_zero_report, na.rm = TRUE),
    n_multi_benefit_overlap = sum(df_flagged$has_multi_benefit_overlap, na.rm = TRUE),
    n_profile_mismatch = sum(df_flagged$query_profile_mismatch, na.rm = TRUE),
    n_distinct_providers = n_distinct(df_flagged$provider, na.rm = TRUE)
  )
}
