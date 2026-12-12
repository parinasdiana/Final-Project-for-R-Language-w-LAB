# =============================================================================
# 02_read_psa.R  -  reader for PSA OpenSTAT (PX-Web) CSV exports
#
# OpenSTAT "Comma delimited" exports put a title line above the header and
# usually spread the months across columns ("2012 January", "2012 February",
# ...). This function finds the header row, reshapes to long format with
# pivot_longer(), and returns one row per series per month:
#   date, year, month, series, value
# =============================================================================

read_psa_monthly <- function(path) {
  stopifnot(file.exists(path))
  lines <- readLines(path, warn = FALSE, encoding = "UTF-8")
  lines <- iconv(lines, from = "", to = "UTF-8", sub = "")

  month_pat <- "(Jan|Feb|Mar|Apr|May|Jun|Jul|Aug|Sep|Oct|Nov|Dec)[a-z]*"
  # header = first line that names months or has a "Year"/"Month" column
  hdr <- which(str_detect(lines, regex(paste0("\\b(19|20)\\d{2}\\b.*", month_pat,
                                              "|", month_pat, ".*\\b(19|20)\\d{2}\\b",
                                              "|\"?Year\"?\\s*[,;]|\"?Month\"?\\s*[,;]"),
                                       ignore_case = TRUE)))[1]
  if (is.na(hdr)) stop("Could not find the header row in ", path)

  raw <- read_csv(I(paste(lines[hdr:length(lines)], collapse = "\n")),
                  col_types = cols(.default = col_character()),
                  na = c("", "NA", "..", "...", "-", "x"),
                  show_col_types = FALSE)
  names(raw) <- str_squish(names(raw))
  raw <- raw |> filter(if_any(everything(), ~ !is.na(.x)))

  to_num <- function(x) suppressWarnings(parse_number(x))

  month_cols <- names(raw)[str_detect(names(raw),
                                      regex(month_pat, ignore_case = TRUE)) &
                             str_detect(names(raw), "(19|20)\\d{2}")]

  if (length(month_cols) >= 2) {
    # Layout A: one column per month, one row per series
    # id columns = text columns only; year columns such as "2018 Annual" are dropped
    id_cols <- setdiff(names(raw), month_cols)
    id_cols <- id_cols[!str_detect(id_cols, "(19|20)\\d{2}")]
    out <- raw |>
      unite("series", all_of(id_cols), sep = " | ", na.rm = TRUE) |>
      pivot_longer(all_of(month_cols), names_to = "period",
                   values_to = "value")
  } else {
    # Layout B: a Year column and a Month column, series in the other columns
    year_col  <- names(raw)[str_detect(names(raw), regex("year", ignore_case = TRUE))][1]
    month_col <- names(raw)[str_detect(names(raw), regex("month", ignore_case = TRUE))][1]
    if (is.na(year_col) || is.na(month_col))
      stop("Unrecognised PSA layout: no month columns and no Year/Month columns")
    raw <- raw |> fill(all_of(year_col))
    val_cols <- setdiff(names(raw), c(year_col, month_col))
    out <- raw |>
      mutate(period = paste(.data[[year_col]], .data[[month_col]])) |>
      select(period, all_of(val_cols)) |>
      pivot_longer(all_of(val_cols), names_to = "series", values_to = "value")
  }

  out |>
    mutate(
      year  = as.integer(str_extract(period, "(19|20)\\d{2}")),
      month = match(str_to_lower(str_sub(str_extract(period,
                      regex(month_pat, ignore_case = TRUE)), 1, 3)),
                    str_to_lower(month.abb)),
      value = to_num(value),
      series = str_remove_all(str_squish(series), "(^|(?<=\\| ))\\.+")
    ) |>
    filter(!is.na(year), !is.na(month)) |>   # drops "Annual"/average columns
    mutate(date = make_date(year, month, 1)) |>
    mutate(file = basename(path)) |>
    select(file, date, year, month, series, value) |>
    arrange(series, date)
}
