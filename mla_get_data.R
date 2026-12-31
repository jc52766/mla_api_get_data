library(httr2)
library(jsonlite)
library(dplyr)
library(purrr)
library(tibble)
library(lubridate)
library(tidyr)

base_url <- "https://api-mlastatistics.mla.com.au"

# date_from 1st date of a month date_to is just last day of that month
date_from <- lubridate::make_date(2025, 5, 1)
date_to <- lubridate::rollforward(date_from)

get_json <- function(path, query = list()) {
  req <- request(base_url) |>
    req_url_path_append(path) |>
    req_user_agent("r-mla-client/1.0") |>
    req_error(is_error = \(resp) FALSE)

  if (length(query) > 0) {
    req <- req |> req_url_query(!!!query)
  }

  resp <- req_perform(req)
  list(
    status = resp_status(resp),
    body   = resp_body_string(resp)
  )
}

to_mla_tibble <- function(res) {
  stopifnot(res$status == 200L)
  parsed <- fromJSON(res$body, simplifyVector = TRUE)
  payload <- if (is.list(parsed) && !is.null(parsed$data)) parsed$data else parsed
  as_tibble(payload)
}

indicators_tbl <- to_mla_tibble(get_json("indicator"))
saleyards_tbl <- to_mla_tibble(get_json("saleyard"))

filter_12m <- function(tbl, date_col) {
  if (nrow(tbl) == 0 || !date_col %in% names(tbl)) {
    return(tbl)
  }

  d <- as.Date(tbl[[date_col]])
  tbl[!is.na(d) & d >= date_from & d <= date_to, , drop = FALSE]
}

parse_mla_payload <- function(body_txt) {
  parsed <- fromJSON(body_txt, simplifyVector = TRUE)
  total_rows <- suppressWarnings(as.integer(parsed[["total number rows"]] %||% NA))
  data_tbl <- if (!is.null(parsed$data) && length(parsed$data) > 0) {
    as_tibble(parsed$data)
  } else {
    tibble()
  }
  list(data = data_tbl, total_rows = total_rows)
}

# Generic paginated fetcher using MLA's `page` query parameter (100 rows/page)
fetch_mla_paginated <- function(path, base_query = list(), page_size = 100L, sleep_sec = 0.25) {
  first_res <- get_json(path, query = c(base_query, list(page = 1L)))
  Sys.sleep(sleep_sec)

  if (first_res$status != 200L) {
    message(path, " page=1 HTTP ", first_res$status)
    return(tibble())
  }

  first_p <- parse_mla_payload(first_res$body)
  if (nrow(first_p$data) == 0) {
    return(tibble())
  }

  total_pages <- if (!is.na(first_p$total_rows) && first_p$total_rows > page_size) {
    ceiling(first_p$total_rows / page_size)
  } else {
    1L
  }

  if (total_pages == 1L) {
    return(first_p$data)
  }

  rest_tbls <- map(2:total_pages, \(pg) {
    res <- get_json(path, query = c(base_query, list(page = pg)))
    Sys.sleep(sleep_sec)
    if (res$status != 200L) {
      message(path, " page=", pg, " HTTP ", res$status)
      return(tibble())
    }
    parse_mla_payload(res$body)$data
  })

  bind_rows(c(list(first_p$data), rest_tbls))
}

f_df_cleanup <- function(df) {
  # E.g. indicator_value mainly coming through as character so if col exists convert to numeric
  # other column types here are explicit just to avoid potential future issues
  df %>%
    mutate_at(vars(one_of("indicator_value")), as.numeric) %>%
    mutate_at(vars(one_of("calendar_date")), as.Date) %>%
    mutate_at(vars(one_of("result_date")), as.Date) %>%
    mutate_at(vars(one_of("indicator_date")), as.Date) %>%
    mutate_at(vars(one_of("head_count")), as.integer) %>%
    mutate_at(vars(one_of("slaughter_count")), as.integer) %>%
    mutate_at(vars(one_of("indicator_id")), as.character) %>%
    mutate(datetime_utc = now("UTC")) # may as well take on an approximate extract time
}

# Report 1
report_1_data <- fetch_mla_paginated(
  path = "report/1",
  base_query = list(
    fromDate = format(date_from, "%Y-%m-%d"),
    toDate   = format(date_to, "%Y-%m-%d")
  )
) %>%
  f_df_cleanup() %>%
  mutate(
    report_number = 1,
    report_description = "Australian Red Meat Exports."
  )

glimpse(report_1_data)

# Report 2

# funny this works fine fetch_mla_paginated("report/2", base_query = list(year=2019))
# so appears only year is required so API documentation appears wrong
# so just keep it simple

report_2_getdata <- function(year = as.integer(format(date_to, "%Y"))) {
  fetch_mla_paginated("report/2",
    base_query = list(year = year)
  ) %>%
    mutate(
      report_number = 2,
      report_description = "Australian Herd and Flock Figures."
    )
}

report_2_data <- report_2_getdata(year = as.integer(format(date_to, "%Y"))) %>%
  f_df_cleanup()

# Report 3

report_3_getdata <- function(from_date = Sys.Date() - 30,
                             to_date = Sys.Date(),
                             categories = NULL) {
  base_q <- list(
    fromDate = format(as.Date(from_date), "%Y-%m-%d"),
    toDate   = format(as.Date(to_date), "%Y-%m-%d")
  )

  if (is.null(categories)) {
    return(fetch_mla_paginated("report/3", base_query = base_q)) %>%
      mutate(
        report_number = 3,
        report_description = "Australian Slaughter and Production."
      )
  }

  dfout <- purrr::map_dfr(categories, \(cat) {
    fetch_mla_paginated("report/3", base_query = c(base_q, list(category = cat)))
  })

  dfout %>%
    mutate(
      report_number = 3,
      report_description = "Australian Slaughter and Production."
    )
}

# Usage (all categories, past 12 months):
report_3_data <- report_3_getdata(from_date = date_from, to_date = date_to) %>%
  f_df_cleanup()

# Or filter to specific categories:
# report_3_data <- report_3_getdata(
#   from_date = "2024-01-01",
#   to_date   = "2026-12-31",
#   categories = c("Cattle (Excl. Calves)", "Sheep", "Lambs")
# )


# Report 4

report_4_getdata <- function(from_date = Sys.Date() - 30,
                             to_date = Sys.Date(),
                             saleyard_ids = NULL,
                             categories = c("Cattle", "Lamb", "Sheep"),
                             sleep_sec = 0.25,
                             max_retries = 2L) {
  base_dates <- list(
    fromDate = format(as.Date(from_date), "%Y-%m-%d"),
    toDate = format(as.Date(to_date), "%Y-%m-%d")
  )

  # grid <- if (is.null(saleyard_ids)) {
  #   tibble::tibble(saleyard_id = NA_character_, category = categories) |>
  #     tidyr::expand_grid(category = categories) |>
  #     dplyr::distinct()
  # } else {
  #   tidyr::expand_grid(saleyard_id = saleyard_ids, category = categories)
  # }

  grid <- if (is.null(saleyard_ids)) {
    tidyr::expand_grid(saleyard_id = NA_character_, category = categories)
  } else {
    tidyr::expand_grid(saleyard_id = saleyard_ids, category = categories)
  }

  outdf <- purrr::pmap_dfr(grid, \(saleyard_id, category) {
    q <- c(base_dates, list(category = category))
    if (!is.na(saleyard_id)) q$saleyardID <- saleyard_id

    attempt <- 0L
    out <- tibble::tibble()
    repeat {
      attempt <- attempt + 1L
      res <- tryCatch(
        fetch_mla_paginated("report/4", base_query = q),
        error = \(e) {
          message("report/4 error [", saleyard_id %||% "ALL", " | ", category, "]: ", conditionMessage(e))
          NULL
        }
      )
      if (!is.null(res)) {
        out <- res
        break
      }
      if (attempt > max_retries) {
        message("report/4 giving up [", saleyard_id %||% "ALL", " | ", category, "]")
        break
      }
      Sys.sleep(sleep_sec * attempt * 2)
    }

    Sys.sleep(sleep_sec)

    if (nrow(out) == 0) {
      return(tibble::tibble())
    }
    dplyr::mutate(
      out,
      query_saleyard_id = saleyard_id,
      query_category = category,
      .before = 1
    )
  })

  outdf %>%
    select(-query_saleyard_id, -query_category) %>%
    mutate(
      report_number = 4,
      report_description = "Australian Saleyard Yardings."
    )
}

report_4_data <- report_4_getdata(from_date = date_from, to_date = date_to) %>%
  f_df_cleanup()

# Or scope to specific saleyards from saleyards_tbl:
# report_4_data <- report_4_getdata(
#   saleyard_ids = saleyards_tbl$saleyard_id,
#   categories = c("Cattle", "Lamb", "Sheep")
# )


# Report 5: All 19 indicators (paginated)
f_report_5_data <- function(indy_id = indicators_tbl$indicator_id,
                            date_from = date_from, date_to = date_to) {
  outdf <- map_dfr(indy_id, \(id) {
    message("Fetching report/5 indicatorID=", id)
    fetch_mla_paginated("report/5", base_query = list(
      indicatorID = id,
      fromDate = format(date_from, "%Y-%m-%d"),
      toDate = format(date_to, "%Y-%m-%d")
    )) |>
      mutate(query_indicator_id = id, .before = 1) |>
      filter_12m("calendar_date")
  })

  outdf %>%
    select(-query_indicator_id) %>%
    mutate(
      report_number = 5,
      report_description = "Australian Livestock Indicators (By Indicator)."
    )
}

report_5_data <- f_report_5_data(date_from = date_from, date_to = date_to) %>%
  f_df_cleanup()

# Report 6

report_6_getdata <- function(indicator_ids,
                             from_date = NULL,
                             to_date = NULL,
                             saleyard_ids = NULL,
                             sleep_sec = 0.25,
                             max_retries = 2L) {
  indicator_ids <- unique(as.character(indicator_ids))
  indicator_ids <- indicator_ids[!is.na(indicator_ids) & nzchar(trimws(indicator_ids))]

  base_dates <- list()
  if (!is.null(from_date)) base_dates$fromDate <- format(as.Date(from_date), "%Y-%m-%d")
  if (!is.null(to_date)) base_dates$toDate <- format(as.Date(to_date), "%Y-%m-%d")

  grid <- if (is.null(saleyard_ids)) {
    tidyr::expand_grid(indicator_id = indicator_ids, saleyard_id = NA_character_)
  } else {
    tidyr::expand_grid(indicator_id = indicator_ids, saleyard_id = as.character(saleyard_ids))
  }

  purrr::pmap_dfr(grid, \(indicator_id, saleyard_id) {
    q <- c(base_dates, list(indicatorID = indicator_id))
    if (!is.na(saleyard_id) && nzchar(saleyard_id)) q$saleyardID <- saleyard_id

    attempt <- 0L
    out <- tibble::tibble()
    repeat {
      attempt <- attempt + 1L
      res <- tryCatch(
        fetch_mla_paginated("report/6", base_query = q),
        error = \(e) {
          message("report/6 error [", indicator_id, " | ", saleyard_id %||% "ALL", "]: ", conditionMessage(e))
          NULL
        }
      )
      if (!is.null(res)) {
        out <- res
        break
      }
      if (attempt > max_retries) {
        message("report/6 giving up [", indicator_id, " | ", saleyard_id %||% "ALL", "]")
        break
      }
      Sys.sleep(sleep_sec * attempt * 2)
    }

    Sys.sleep(sleep_sec)

    if (nrow(out) == 0) {
      return(tibble::tibble())
    }
    dplyr::mutate(
      out,
      query_indicator_id = indicator_id,
      query_saleyard_id = saleyard_id,
      .before = 1
    ) %>%
      mutate(
        report_number = 6,
        report_description = "Australian Livestock Indicators (By Saleyard)."
      )
  })
}

# Smoke test on the 3 IDs that passed the probe:
# report_6_data <- report_6_getdata(
#   indicator_ids = c("0", "1", "2"),
#   from_date = "2026-01-01",
#   to_date = "2026-03-31"
# )

ids <- indicators_tbl$indicator_id |>
  as.character() |>
  unique()
ids <- ids[!is.na(ids) & nzchar(trimws(ids))]

id_batches <- split(ids, ceiling(seq_along(ids) / 5))

f_report_6_all <- function(id_batches = id_batches, date_from, date_to) {
  outdf <- purrr::map_dfr(id_batches, \(batch) {
    print(glue::glue("batch = {batch}"))
    report_6_getdata(
      indicator_ids = batch,
      from_date = date_from,
      to_date = date_to,
      sleep_sec = 0.5
    )
  })

  outdf %>%
    select(-query_indicator_id, -query_saleyard_id)
}

report_6_data <- f_report_6_all(id_batches = id_batches, date_from = date_from, date_to = date_to) %>%
  f_df_cleanup()

# Report 7

report_7_getdata <- function(country_ids = c("AUS", "USA"),
                             from_date = NULL,
                             to_date = NULL,
                             sleep_sec = 0.25,
                             max_retries = 2L) {
  country_ids <- unique(as.character(country_ids))
  country_ids <- country_ids[!is.na(country_ids) & nzchar(trimws(country_ids))]

  base_dates <- list()
  if (!is.null(from_date)) base_dates$fromDate <- format(as.Date(from_date), "%Y-%m-%d")
  if (!is.null(to_date)) base_dates$toDate <- format(as.Date(to_date), "%Y-%m-%d")

  purrr::map_dfr(country_ids, \(country_id) {
    q <- c(base_dates, list(countryID = country_id))

    attempt <- 0L
    out <- tibble::tibble()
    repeat {
      attempt <- attempt + 1L
      res <- tryCatch(
        fetch_mla_paginated("report/7", base_query = q),
        error = \(e) {
          message("report/7 error [", country_id, "]: ", conditionMessage(e))
          NULL
        }
      )
      if (!is.null(res)) {
        out <- res
        break
      }
      if (attempt > max_retries) {
        message("report/7 giving up [", country_id, "]")
        break
      }
      Sys.sleep(sleep_sec * attempt * 2)
    }

    Sys.sleep(sleep_sec)

    if (nrow(out) == 0) {
      return(tibble::tibble())
    }
    outdf <- dplyr::mutate(
      out,
      query_country_id = country_id,
      .before = 1
    )

    outdf %>%
      select(-query_country_id) %>%
      mutate(
        report_number = 7,
        report_description = "Global Cattle Prices."
      )
  })
}

# Usage (both AUS and USA, API default date range):
report_7_data <- report_7_getdata(from_date = date_from, to_date = date_to) %>%
  f_df_cleanup()

# Or scope to a specific window / country:
# report_7_data <- report_7_getdata(
#   country_ids = c("AUS", "USA"),
#   from_date = "2026-01-01",
#   to_date = "2026-03-31"
# )

# Report 8

report_8_getdata <- function(from_date = NULL,
                             to_date = NULL,
                             sleep_sec = 0.25,
                             max_retries = 2L) {
  q <- list()
  if (!is.null(from_date)) q$fromDate <- format(as.Date(from_date), "%Y-%m-%d")
  if (!is.null(to_date)) q$toDate <- format(as.Date(to_date), "%Y-%m-%d")

  attempt <- 0L
  out <- tibble::tibble()
  repeat {
    attempt <- attempt + 1L
    res <- tryCatch(
      fetch_mla_paginated("report/8", base_query = q),
      error = \(e) {
        message("report/8 error: ", conditionMessage(e))
        NULL
      }
    )
    if (!is.null(res)) {
      out <- res
      break
    }
    if (attempt > max_retries) {
      message("report/8 giving up")
      break
    }
    Sys.sleep(sleep_sec * attempt * 2)
  }

  out %>%
    mutate(
      report_number = 8,
      report_description = "US Domestic Cattle Prices."
    )
}

report_8_data <- report_8_getdata(from_date = date_from, to_date = date_to) %>%
  f_df_cleanup()

# Report 9

report_9_getdata <- function(from_date = NULL,
                             to_date = NULL,
                             sleep_sec = 0.25,
                             max_retries = 2L) {
  q <- list()
  if (!is.null(from_date)) q$fromDate <- format(as.Date(from_date), "%Y-%m-%d")
  if (!is.null(to_date)) q$toDate <- format(as.Date(to_date), "%Y-%m-%d")

  attempt <- 0L
  out <- tibble::tibble()
  repeat {
    attempt <- attempt + 1L
    res <- tryCatch(
      fetch_mla_paginated("report/9", base_query = q),
      error = \(e) {
        message("report/9 error: ", conditionMessage(e))
        NULL
      }
    )
    if (!is.null(res)) {
      out <- res
      break
    }
    if (attempt > max_retries) {
      message("report/9 giving up")
      break
    }
    Sys.sleep(sleep_sec * attempt * 2)
  }

  out %>%
    mutate(
      report_number = 9,
      report_description = "US Imported Meat Prices."
    )
}

report_9_data <- report_9_getdata(from_date = date_from, to_date = date_to) %>%
  f_df_cleanup()

# Report 10

report_10_getdata <- function(state_ids = c("NSW", "SA", "VIC", "QLD", "WA", "TAS"),
                              species = c("Cattle", "Calves", "Sheep", "Lambs", "Goat"),
                              from_date = NULL,
                              to_date = NULL,
                              sleep_sec = 0.25,
                              max_retries = 2L) {
  state_ids <- unique(as.character(state_ids))
  state_ids <- state_ids[!is.na(state_ids) & nzchar(trimws(state_ids))]

  species <- unique(as.character(species))
  species <- species[!is.na(species) & nzchar(trimws(species))]

  base_dates <- list()
  if (!is.null(from_date)) base_dates$fromDate <- format(as.Date(from_date), "%Y-%m-%d")
  if (!is.null(to_date)) base_dates$toDate <- format(as.Date(to_date), "%Y-%m-%d")

  grid <- tidyr::expand_grid(state_id = state_ids, species = species)

  outdf <- purrr::pmap_dfr(grid, \(state_id, species) {
    q <- c(base_dates, list(stateID = state_id, species = species))

    attempt <- 0L
    out <- tibble::tibble()
    repeat {
      attempt <- attempt + 1L
      res <- tryCatch(
        fetch_mla_paginated("report/10", base_query = q),
        error = \(e) {
          message("report/10 error [", state_id, " | ", species, "]: ", conditionMessage(e))
          NULL
        }
      )
      if (!is.null(res)) {
        out <- res
        break
      }
      if (attempt > max_retries) {
        message("report/10 giving up [", state_id, " | ", species, "]")
        break
      }
      Sys.sleep(sleep_sec * attempt * 2)
    }

    Sys.sleep(sleep_sec)

    if (nrow(out) == 0) {
      return(tibble::tibble())
    }
    dplyr::mutate(
      out,
      query_state_id = state_id,
      query_species = species,
      .before = 1
    )
  })

  outdf %>%
    select(-query_state_id, -query_species) %>%
    mutate(
      report_number = 10,
      report_description = "Australian National Livestock Reporting Service (NLRS) Slaughter."
    )
}

# must provide date range 7 days before today!!! else this message
# {
# "Message": "Please provide date range 7 days before today!"
# }
report_10_data <- report_10_getdata(from_date = date_from, to_date = date_to) %>%
  f_df_cleanup()


# combine all into single DF
# stack all into just 1 big dataframe
df_all <- bind_rows(list(
  report_1_data, report_2_data, report_3_data,
  report_4_data, report_5_data, report_6_data,
  report_7_data, report_8_data, report_9_data,
  report_10_data
))

# 2 date columns: calendar_date, result_date, indicator_date
# 2 of the 3 have NA's each row
# so just use 1 date column
df_all <- df_all %>%
  mutate(final_date = ifelse(!is.na(result_date), result_date,
    ifelse(!is.na(calendar_date), calendar_date,
      indicator_date
    )
  ) %>% as.Date())

# reorder columns based on data type
df_all_reordered <- df_all %>%
  select(all_of(sort(names(.)))) %>%
  select(
    where(\(x) inherits(x, c("Date", "POSIXt"))),
    where(is.character),
    where(is.integer),
    where(is.numeric),
    everything()
  )

# to write to parquet:
if (1) {
  library(arrow)
  write_parquet(df_all_reordered,
    glue::glue("./output/data_{format(date_from,'%Y%m%d')}_{format(date_to,'%Y%m%d')}_{format(now('UTC'),'%Y%m%d%H%M%S')}.parquet"),
    compression = "zstd"
  )
}

# then to collect all parquets files into one big single DF:
if (0) {
  df <- open_dataset("output/") |>
    collect()
}
