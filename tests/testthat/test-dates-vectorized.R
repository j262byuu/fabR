# Generated against fabR 2.1.1 released behaviour; values must not change.

test_that("vectorized parsers give the same per-format counts as row-by-row parsing", {
  fmts <- c("ymd","ydm","dmy","myd","mdy","dym","my","ym")
  P <- function(f) getExportedValue("lubridate", f)
  vec_counts <- function(v) vapply(fmts, function(f)
    sum(!is.na(suppressWarnings(P(f)(v, quiet = TRUE)))), integer(1))
  row_counts <- function(v) vapply(fmts, function(f)
    sum(vapply(v, function(z)
      !is.na(suppressWarnings(P(f)(z, quiet = TRUE))), logical(1))), integer(1))

  cases <- list(
    iso       = c("2009-09-03","1983-07-19","2003-01-14","2010-09-29","1509-11-30"),
    ambiguous = c("1983-19-07","1983-10-13","2009-09-03","1509-11-30"),
    us_mdy    = c("12/13/2015","01/02/2016","11/30/2017"),
    month_yr  = c("2019-05","2020-11","1999-01"),
    non_date  = c("198-07-19","150-11-3d0","coucou","19-19-19"),
    mixed_yy  = c("2020-01-02","20-01-02","99-12-31"),
    text_mon  = c("31 jan 2017","2017 october the 2nd","1988/12/17"))

  for (nm in names(cases))
    expect_identical(vec_counts(cases[[nm]]), row_counts(cases[[nm]]), info = nm)
})

test_that("which_any_date() returns the per-value candidate formats", {
  expect_identical(
    suppressWarnings(which_any_date(c(
      "1983-07-19", "31 jan 2017", "1988/12/17", "31-02-05", "02-02-02",
      "2017 october the 2nd", "02-07-2012", "19-07-83", "19-19-19"))),
    c("ymd", "dmy", "ymd", "ymd", "ymd", "ymd", "dmy, mdy", "dmy",
      NA_character_))
  expect_identical(
    suppressWarnings(which_any_date(c("02-03-1982", "09-01-1958",
                                      "12-11-1999"))),
    c("dmy, mdy", "dmy, mdy", "dmy, mdy"))
  expect_identical(
    suppressWarnings(which_any_date(c(NA_character_, "2001-01-01",
                                      NA_character_, "junk"))),
    c("ymd", "ymd", "ymd", NA_character_))
  expect_identical(
    suppressWarnings(which_any_date(c("2019-05", "2020-11"))),
    c("ydm, dym, ym", "ydm, dym, ym"))
  expect_identical(suppressWarnings(which_any_date(c("zzz", "---"))), c(NA, NA))
  expect_identical(which_any_date(character(0)), "ymd")
  expect_identical(
    suppressWarnings(which_any_date(c(NA_character_, NA_character_))),
    c("ymd", "ymd"))
})

test_that("as_any_date() casts mixed-format columns unchanged", {
  expect_identical(
    suppressWarnings(as_any_date(c(
      "1983-07-19", "31 jan 2017", "1988/12/17", "31-02-05", "02-02-02",
      "2017 october the 2nd", "02-07-2012", "19-07-83", "19-19-19"))),
    as.Date(c(
      "1983-07-19", "2017-01-31", "1988-12-17", "2031-02-05", "2002-02-02",
      "2017-10-02", NA_character_, "1983-07-19", NA_character_)))
  expect_identical(
    suppressWarnings(as_any_date(c("02-03-1982", "09-01-1958", "12-11-1999"))),
    as.Date(rep(NA_character_, 3)))
  expect_identical(
    suppressWarnings(as_any_date(c(NA_character_, "2001-01-01",
                                   NA_character_, "junk"))),
    as.Date(c(NA_character_, "2001-01-01", NA_character_, NA_character_)))
  expect_identical(
    suppressWarnings(as_any_date(c("2019-05", "2020-11"))),
    as.Date(rep(NA_character_, 2)))
  expect_identical(
    suppressWarnings(as_any_date(c("zzz", "---"))),
    as.Date(rep(NA_character_, 2)))
})

test_that("a rare format survives the internal block boundary", {
  # The parsers are applied in blocks of 99. A format that occurs once in a
  # 100-value column therefore appears in only one block, and in the
  # `rare_alone_*` case is the sole member of its block. Expected values below
  # are fabR 2.1.1 behaviour.
  ymd_at <- function(i) sprintf("%04d-%02d-%02d",
                                1900 + (i %% 120), 1 + (i %% 12), 1 + (i %% 28))
  # day > 12 so the value is unambiguously mdy; an ambiguous one would be
  # NA'd by design and the test would prove nothing
  mdy_at <- function(i) sprintf("%02d/%02d/%04d", 1 + (i %% 12),
                                13 + (i %% 16), 1900 + (i %% 120))

  # n = 100 -> blocks of 99 + 1
  v <- ymd_at(seq_len(100)); v[50] <- mdy_at(50)
  expect_identical(suppressWarnings(which_any_date(v))[50], "mdy")
  expect_identical(suppressWarnings(as_any_date(v))[50], as.Date("1950-03-15"))
  expect_equal(sum(!is.na(suppressWarnings(as_any_date(v)))), 100L)

  # the rare value is the only member of the second block
  v <- ymd_at(seq_len(100)); v[100] <- mdy_at(100)
  expect_identical(suppressWarnings(which_any_date(v))[100], "mdy")
  expect_equal(sum(!is.na(suppressWarnings(as_any_date(v)))), 100L)

  # n = 99 -> a single block, no splitting at all (control)
  v <- ymd_at(seq_len(99)); v[50] <- mdy_at(50)
  expect_identical(suppressWarnings(which_any_date(v))[50], "mdy")
  expect_identical(suppressWarnings(as_any_date(v))[50], as.Date("1950-03-15"))
  expect_equal(sum(!is.na(suppressWarnings(as_any_date(v)))), 99L)
})

# NOTE: the two tests below encode intentional behaviour changes of this PR.
# Both fail on fabR 2.1.1 and pass after the patch.

test_that("as_any_date() does not warn about missing values", {
  # NA entries must not raise "All formats failed to parse"; a genuinely
  # ambiguous value must still raise its own warning.
  w <- character()
  withCallingHandlers(
    as_any_date(c("2001-01-01", NA, "2002-02-02", NA, "09-01-1958")),
    warning = function(cnd) {
      w <<- c(w, conditionMessage(cnd)); invokeRestart("muffleWarning") })
  expect_length(w, 1L)
  expect_match(w, "Ambiguous date format")
})

test_that("a value containing an apostrophe no longer breaks the parser", {
  # lubridate accepts an apostrophe as a non-digit separator, so "2020'01'31"
  # parses as ymd. fabR 2.1.1 pasted such values into a code string and
  # eval(parse())-ed it, which is not valid R. It only triggers when the column
  # is NOT an exact match, so that the generated-code branch is taken at all.
  expect_identical(
    suppressWarnings(as_any_date(c("2020'01'31", "zzz"))),
    as.Date(c("2020-01-31", NA_character_)))
  expect_identical(
    suppressWarnings(as_any_date(c("2020'01'31", "31/12/2020"))),
    as.Date(c("2020-01-31", "2020-12-31")))
})
