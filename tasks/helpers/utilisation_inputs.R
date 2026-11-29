# Preserve genuine missing observations as zero, but reject malformed values.
parse_utilisation <- function(x) {
  text <- trimws(as.character(x))
  missing <- is.na(x) | text == ""
  negative <- !missing & grepl("^\\(.*\\)$", text)
  text[negative] <- sub("^\\((.*)\\)$", "\\1", text[negative])
  text <- trimws(sub("^\\$", "", text))
  pattern <- "^[+-]?(?:[0-9]+|[0-9]{1,3}(?:,[0-9]{3})+)(?:\\.[0-9]*)?(?:[eE][+-]?[0-9]+)?$|^[+-]?\\.[0-9]+(?:[eE][+-]?[0-9]+)?$"
  valid <- missing | grepl(pattern, text, perl=TRUE)
  if (any(!valid)) stop("Malformed utilisation values: ", paste(head(unique(x[!valid]),5),collapse=", "))
  value <- suppressWarnings(as.numeric(gsub(",", "", text, fixed=TRUE)))
  value[missing] <- 0
  value[negative] <- -abs(value[negative])
  if (any(!is.finite(value))) stop("Non-finite utilisation values.")
  value
}

# The default preserves the existing monthly-inflation adjustment. GDP mode uses
# the frozen FRED/BEA GDPCTPI quarterly index without changing nominal inputs.
price_adjustment_source_path <- function(
    legacy_path,
    method = Sys.getenv("ESMO_MIDAS_PRICE_INDEX", "legacy")) {
  if (length(method) != 1L || is.na(method) || !method %in% c("legacy", "gdp"))
    stop("ESMO_MIDAS_PRICE_INDEX must be 'legacy' or 'gdp'.")
  if (method == "legacy") return(legacy_path)
  Sys.getenv("ESMO_MIDAS_GDPCTPI_PATH",
             "archive/experiments/gdp_price_index/source/GDPCTPI_fred.csv")
}

price_adjustment_to_2024q4 <- function(
    legacy_path,
    method = Sys.getenv("ESMO_MIDAS_PRICE_INDEX", "legacy")) {
  path <- price_adjustment_source_path(legacy_path, method)
  if (method == "legacy") {
    x <- read.csv(path, stringsAsFactors = FALSE)
    if (!all(c("year", "month", "monthly_inflation_rate_percent") %in% names(x)) ||
        anyNA(x[c("year", "month")]) ||
        any(x$month < 1 | x$month > 12 | x$month != floor(x$month)) ||
        any(x$year != floor(x$year))) stop("Invalid inflation year/month.")
    x$month_index <- x$year * 12L + x$month
    target <- 2024L * 12L + 12L
    x <- x[x$month_index <= target, ]
    if (!nrow(x) || anyDuplicated(x$month_index) ||
        (min(x$month_index) - 1L) %% 12L + 1L != 1L ||
        !setequal(x$month_index, seq.int(min(x$month_index), target)))
      stop("Inflation data require contiguous, unique full months through December 2024.")
    x$rate <- suppressWarnings(as.numeric(x$monthly_inflation_rate_percent))
    if (any(!is.finite(x$rate)) || any(x$rate <= -100)) stop("Invalid inflation rate.")
    x$q <- x$year * 4L + (x$month - 1L) %/% 3L + 1L
    rates <- aggregate(1 + x$rate / 100, list(q = x$q), prod)
    rates <- rates[order(rates$q), ]
    factor <- vapply(seq_len(nrow(rates)), function(i) {
      if (i == nrow(rates)) 1 else prod(rates$x[seq.int(i + 1L, nrow(rates))])
    }, numeric(1))
    return(data.frame(
      quarter_label = paste0("Q", (rates$q - 1L) %% 4L + 1L, ".", (rates$q - 1L) %/% 4L),
      discount_to_2024q4 = factor
    ))
  }

  x <- read.csv(path, stringsAsFactors = FALSE)
  if (!all(c("observation_date", "GDPCTPI") %in% names(x)))
    stop("GDPCTPI source must contain observation_date and GDPCTPI columns: ", path)
  date <- as.Date(x$observation_date, format = "%Y-%m-%d")
  month <- as.integer(format(date, "%m"))
  year <- as.integer(format(date, "%Y"))
  if (anyNA(date) || anyDuplicated(date) || any(!month %in% c(1L, 4L, 7L, 10L)) ||
      any(as.integer(format(date, "%d")) != 1L))
    stop("GDPCTPI dates must be unique quarter-start dates.")
  x$index <- suppressWarnings(as.numeric(x$GDPCTPI))
  if (any(!is.finite(x$index)) || any(x$index <= 0))
    stop("GDPCTPI values must be finite and positive.")
  x$q <- year * 4L + (month - 1L) %/% 3L + 1L
  expected <- seq.int(2015L * 4L + 1L, 2024L * 4L + 4L)
  if (!identical(sort(x$q), expected))
    stop("GDPCTPI requires unique, contiguous quarterly data from 2015Q1 through 2024Q4.")
  target <- x$index[x$q == 2024L * 4L + 4L]
  data.frame(
    quarter_label = paste0("Q", (x$q - 1L) %% 4L + 1L, ".", (x$q - 1L) %/% 4L),
    discount_to_2024q4 = target / x$index
  )
}

assert_pair_sets <- function(x,y,keys) {
  a <- unique(x[keys]); b <- unique(y[keys])
  if (anyNA(a) || anyNA(b) || nrow(dplyr::anti_join(a,b,by=keys)) ||
      nrow(dplyr::anti_join(b,a,by=keys))) stop("Drug-country pair sets differ.")
}

assert_complete_window <- function(x,pairs,keys,relative_quarter,n_quarters) {
  assert_pair_sets(x,pairs,keys)
  q <- x[[relative_quarter]]
  if (anyNA(q) || any(!q %in% seq_len(n_quarters)) ||
      anyDuplicated(x[c(keys,relative_quarter)])) stop("Invalid or duplicate follow-up quarters.")
  counts <- dplyr::count(x, dplyr::across(dplyr::all_of(keys)))
  if (any(counts$n!=n_quarters)) stop("Incomplete follow-up quarter sequence.")
}
