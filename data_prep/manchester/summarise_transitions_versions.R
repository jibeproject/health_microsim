# =============================================================================
# summarise_transitions_versions.R
#
# Per-cause summary statistics for the calibrated transitions files, across as
# many dated versions as you point it at. Produces:
#
#   transitions_summary_by_cause.csv   long: one row per cause x version
#   transitions_mean_wide.csv          mean rate, versions across the columns
#   transitions_median_wide.csv        median rate, versions across the columns
#
# and prints the mean and median tables to the console.
#
# WHY BOTH MEAN AND MEDIAN. The mean over all (lsoa x sex x age) rows weights
# all 101 ages equally, so it is dominated by ages 95-100 where rates are
# highest and almost nobody lives. The median is far closer to what happened at
# a typical cell. When the two disagree sharply, the difference is at the top of
# the age range -- read the median, or better, a population-weighted figure.
#
# COLUMN LAYOUTS DIFFER BETWEEN VINTAGES. The May file is
#   age, sex, lsoa21cd, LAD22NM, cause, rate, rate_raw
# the August files are
#   lsoa21cd, sex, cause, age, LAD22NM, imd_decile, rate, rate_raw
# Columns are selected by NAME, so both work; imd_decile is simply absent from
# the earlier one.
#
# MEMORY. Each file is ~460 MB and 6.0 M rows. data.table::fread is used where
# available and only the four needed columns are read. Files are processed one
# at a time and dropped before the next, so peak usage stays near one file.
# =============================================================================

suppressPackageStartupMessages({
  library(dplyr); library(tidyr); library(readr); library(here)
})

use_dt <- requireNamespace("data.table", quietly = TRUE)
if (!use_dt)
  message("data.table not installed -- falling back to readr, which is slower ",
          "and uses more memory. install.packages('data.table') is worth it here.")

# -----------------------------------------------------------------------------
# CONFIG -- label = filename, oldest first. Edit to taste.
# -----------------------------------------------------------------------------
DIR <- here::here("manchester/health/processed")

FILES <- c(
  may15 = "health_transitions_manchester_150526.csv",
  aug07 = "health_transitions_manchester_07082026.csv",
  aug13 = "health_transitions_manchester_13082026.csv",
  aug21 = "health_transitions_manchester_210826.csv"
)

OUT <- DIR   # where the three CSVs are written

say <- function(...) message(format(Sys.time(), "[%H:%M:%S]  "), ...)
hdr <- function(x) message("\n", strrep("=", 78), "\n", x, "\n", strrep("=", 78))

# -----------------------------------------------------------------------------
# read one file, keeping only what is needed
# -----------------------------------------------------------------------------
read_slim <- function(path) {
  want <- c("cause", "age", "rate", "rate_raw")
  if (use_dt) {
    hdr_names <- names(data.table::fread(path, nrows = 0))
    miss <- setdiff(want, hdr_names)
    if (length(miss)) stop("missing column(s) in ", basename(path), ": ",
                           paste(miss, collapse = ", "))
    data.table::fread(path, select = want, showProgress = FALSE)
  } else {
    hdr_names <- names(suppressMessages(read_csv(path, n_max = 0,
                                                 show_col_types = FALSE)))
    miss <- setdiff(want, hdr_names)
    if (length(miss)) stop("missing column(s) in ", basename(path), ": ",
                           paste(miss, collapse = ", "))
    ctypes <- rep("-", length(hdr_names))
    ctypes[match(c("cause"), hdr_names)]           <- "c"
    ctypes[match(c("age", "rate", "rate_raw"), hdr_names)] <- "d"
    suppressMessages(read_csv(path, col_types = paste(ctypes, collapse = ""),
                              show_col_types = FALSE))
  }
}

# -----------------------------------------------------------------------------
# summarise one file
# -----------------------------------------------------------------------------
summarise_one <- function(path, label) {
  say("reading ", basename(path))
  d <- read_slim(path)
  say("  ", format(nrow(d), big.mark = ","), " rows, ",
      dplyr::n_distinct(d$cause), " causes")

  out <- as.data.frame(d) %>%
    group_by(cause) %>%
    summarise(
      n          = n(),
      n_zero     = sum(rate == 0, na.rm = TRUE),
      n_na       = sum(is.na(rate)),
      mean       = mean(rate, na.rm = TRUE),
      median     = median(rate, na.rm = TRUE),
      p25        = unname(quantile(rate, .25, na.rm = TRUE)),
      p75        = unname(quantile(rate, .75, na.rm = TRUE)),
      p95        = unname(quantile(rate, .95, na.rm = TRUE)),
      p99        = unname(quantile(rate, .99, na.rm = TRUE)),
      max        = max(rate, na.rm = TRUE),
      # age at which the cross-LSOA mean rate peaks. A peak at 96-99 is the
      # signature of the duplicated-age bug: it put the maximum in the
      # duplicated range, which disabled peak-flattening downstream.
      peak_age   = { m <- tapply(rate, age, mean, na.rm = TRUE)
                     as.integer(names(m)[which.max(m)]) },
      # pre-PIF, to confirm a change came from the rates and not the PIF
      mean_raw   = mean(rate_raw, na.rm = TRUE),
      median_raw = median(rate_raw, na.rm = TRUE),
      .groups = "drop"
    ) %>%
    mutate(version = label, .before = 1)

  rm(d); invisible(gc(FALSE))
  out
}

# -----------------------------------------------------------------------------
# run
# -----------------------------------------------------------------------------
paths <- file.path(DIR, FILES)
names(paths) <- names(FILES)
missing <- paths[!file.exists(paths)]
if (length(missing)) {
  say("MISSING, and will be skipped:")
  for (m in missing) say("   ", m)
  paths <- paths[file.exists(paths)]
}
stopifnot(length(paths) > 0)

summ <- bind_rows(lapply(names(paths),
                         function(k) summarise_one(paths[[k]], k)))

# keep the configured order for display
summ <- summ %>% mutate(version = factor(version, levels = names(FILES))) %>%
  arrange(cause, version)

write_csv(summ, file.path(OUT, "transitions_summary_by_cause.csv"))
say("wrote transitions_summary_by_cause.csv")

# -----------------------------------------------------------------------------
# wide tables, with ratios against the first and previous versions
# -----------------------------------------------------------------------------
vers <- levels(droplevels(summ$version))
first_v <- vers[1]; last_v <- vers[length(vers)]
prev_v  <- if (length(vers) > 1) vers[length(vers) - 1] else first_v

widen <- function(col) {
  w <- summ %>%
    select(cause, version, value = all_of(col)) %>%
    pivot_wider(names_from = version, values_from = value)
  w[[paste0(last_v, "/", first_v)]] <- w[[last_v]] / w[[first_v]]
  if (prev_v != first_v)
    w[[paste0(last_v, "/", prev_v)]] <- w[[last_v]] / w[[prev_v]]
  w %>% arrange(.data[[paste0(last_v, "/", prev_v)]])
}

mean_wide   <- widen("mean")
median_wide <- widen("median")

write_csv(mean_wide,   file.path(OUT, "transitions_mean_wide.csv"))
write_csv(median_wide, file.path(OUT, "transitions_median_wide.csv"))

hdr("MEAN rate by cause and version")
print(as.data.frame(mean_wide), row.names = FALSE, digits = 4)

hdr("MEDIAN rate by cause and version")
print(as.data.frame(median_wide), row.names = FALSE, digits = 4)

hdr("Distribution of the latest version")
print(as.data.frame(
  summ %>% filter(version == last_v) %>%
    select(cause, n_zero, median, mean, p75, p95, p99, max, peak_age) %>%
    arrange(desc(mean))
), row.names = FALSE, digits = 4)

hdr("Peak age by version -- 96-99 indicates the duplicated-age bug")
print(as.data.frame(
  summ %>% select(cause, version, peak_age) %>%
    pivot_wider(names_from = version, values_from = peak_age)
), row.names = FALSE)

hdr("Reading these tables")
say("The MEAN weights all 101 ages equally, so it is dominated by ages 95-100")
say("where rates are highest and the population is tiny. Where mean and median")
say("disagree sharply, the difference sits at the top of the age range.")
say("")
say("The MEDIAN is close to a typical (lsoa, sex, age) cell. For the August 13")
say("to August 21 comparison it should land on the M1 constants (0.885 female,")
say("0.897 male) for the eight mortality-fallback causes, and on exactly 1.000")
say("for the ten NDRS cancers.")
say("")
say("Neither is the number to quote for burden. Use a population-weighted")
say("figure -- see verify_m1_fix.R section 6.")
say("")
say("wrote 3 files to ", OUT)
