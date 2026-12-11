library(nparACT)

assert_eq <- function(actual, expected, label = "") {
  eq <- all.equal(actual, expected, check.attributes = FALSE)
  if (!isTRUE(eq)) {
    stop(sprintf("Assertion failed [%s]: %s", label, paste(eq, collapse = "; ")), call. = FALSE)
  }
}

assert_err <- function(expr, pattern, label = "") {
  ok <- tryCatch({
    force(expr)
    FALSE
  }, error = function(e) {
    if (!grepl(pattern, conditionMessage(e), fixed = TRUE)) {
      stop(sprintf("Wrong error message [%s]: got '%s', expected '%s'",
                   label, conditionMessage(e), pattern), call. = FALSE)
    }
    TRUE
  })
  if (!ok) {
    stop(sprintf("Expected error [%s] matching '%s', but succeeded", label, pattern), call. = FALSE)
  }
}

data(sleepstudy)

# 1. Exact sleepstudy values (fixed formula vs legacy CRAN v0.8 quirk)
r_fixed <- nparACT_base(sleepstudy, SR = 4 / 60)
expected_fixed <- data.frame(
  IS = 0.66, IV = 0.64, RA = 0.97,
  L5 = 1.70, L5_starttime = "01:19:00",
  M10 = 111.05, M10_starttime = "12:15:00",
  stringsAsFactors = FALSE
)
assert_eq(r_fixed, expected_fixed, "sleepstudy fixed default")

r_cran <- nparACT_base(sleepstudy, SR = 4 / 60, legacy_cran = TRUE)
expected_cran <- expected_fixed
expected_cran$IS <- 0.64
assert_eq(r_cran, expected_cran, "sleepstudy legacy_cran = TRUE")

# Legacy string variable-name input from CRAN v0.8
assert_eq(nparACT_base("sleepstudy", SR = 4 / 60), expected_fixed, "legacy string data name")

# 2. Flex function & Lflex = 300 equivalence to L5
rf_300 <- nparACT_flex(sleepstudy, SR = 4 / 60, minutes = 300)
assert_eq(rf_300$Lflex, rf_300$L5, "Lflex(300) == L5")
assert_eq(rf_300$Lflex_starttime, rf_300$L5_starttime, "Lflex(300) starttime == L5_starttime")

rf_435 <- nparACT_flex(sleepstudy, SR = 4 / 60, minutes = 435)
assert_eq(rf_435[, 1:7], expected_fixed, "flex first 7 cols match base")
stopifnot(is.numeric(rf_435$Lflex), nzchar(rf_435$Lflex_starttime))

# 3. Caller data.frame must NOT be mutated in-place
t_posix <- seq(as.POSIXct("2016-01-04 20:00:00", tz = "UTC"), by = 15, length.out = nrow(sleepstudy))
caller_df <- data.frame(my_ts = t_posix, my_act = as.numeric(sleepstudy[[2]]))
r_posix <- nparACT_base(caller_df, SR = 4 / 60)
assert_eq(names(caller_df), c("my_ts", "my_act"), "caller column names preserved")
assert_eq(r_posix, expected_fixed, "POSIXct + numeric input")

# 4. 2-column slash dates & character activity, plus 3-column (date, time, activity)
slash_df <- data.frame(
  ts = gsub("-", "/", as.character(sleepstudy[[1]]), fixed = TRUE),
  act = as.character(sleepstudy[[2]]),
  stringsAsFactors = FALSE
)
assert_eq(nparACT_base(slash_df, SR = 4 / 60), expected_fixed, "slash dates + char activity")

parts <- do.call(rbind, strsplit(as.character(sleepstudy[[1]]), " ", fixed = TRUE))
three_col_df <- data.frame(
  d = parts[, 1],
  t = parts[, 2],
  a = sleepstudy[[2]],
  stringsAsFactors = FALSE
)
assert_eq(nparACT_base(three_col_df, SR = 4 / 60), expected_fixed, "3-column character input")
assert_eq(nparACT_flex(three_col_df, SR = 4 / 60, minutes = 435), rf_435, "3-column flex input")

# 3-column with difftime time column
three_col_dt <- data.frame(
  d = parts[, 1],
  t = as.difftime(parts[, 2], format = "%H:%M:%S", units = "secs"),
  a = sleepstudy[[2]]
)
assert_eq(nparACT_base(three_col_dt, SR = 4 / 60), expected_fixed, "3-column difftime input")

# 5. Midnight 00:00:00 start time & L5_starttime == "00:00:00" (R >= 4.3 POSIXct check)
t_mid <- seq(as.POSIXct("2020-06-01 00:00:00", tz = "UTC"), by = 60, length.out = 2880)
# Construct activity low from 00:00..04:59 (mins 1..300) and high from 10:00..19:59 (mins 601..1200)
day1_act <- rep(20, 1440)
day1_act[1:300] <- 2
day1_act[601:1200] <- 200
mid_df <- data.frame(time = t_mid, activity = rep(day1_act, 2))
r_mid <- nparACT_base(mid_df, SR = 1 / 60)
assert_eq(r_mid$L5, 2.0, "midnight L5 value")
assert_eq(r_mid$L5_starttime, "00:00:00", "midnight L5_starttime not NA")
assert_eq(r_mid$M10, 200.0, "midnight M10 value")
assert_eq(r_mid$M10_starttime, "10:00:00", "midnight M10_starttime")
assert_eq(r_mid$IS, 1.0, "perfect periodic rhythm IS == 1.0")

# 6. Cutoff filtering & partial days (fulldays = TRUE vs FALSE)
r_cut <- nparACT_base(mid_df, SR = 1 / 60, cutoff = 50)
assert_eq(r_cut$L5, 0.0, "cutoff zeroes out values < 50")
assert_eq(r_cut$RA, 1.0, "RA == 1 when L5 == 0 and M10 > 0")

# 2.5 days of data: fulldays = TRUE matches 2 days
extra_df <- rbind(sleepstudy, sleepstudy[1:2880, ])
assert_eq(nparACT_base(extra_df, SR = 4 / 60, fulldays = TRUE), expected_fixed, "fulldays = TRUE truncates")
r_partial <- nparACT_base(extra_df, SR = 4 / 60, fulldays = FALSE)
stopifnot(is.finite(r_partial$IS), is.finite(r_partial$IV))

# 7. Directory batch processing across all file formats & thread counts
td <- file.path(tempdir(), "nparact_test_suite_dir")
unlink(td, recursive = TRUE)
dir.create(td, recursive = TRUE)

# Format A: write.table quoted whitespace ("2016-01-04 20:00:00" 46)
write.table(sleepstudy, file = file.path(td, "01_quoted_space.txt"),
            row.names = FALSE, col.names = FALSE, quote = TRUE)
# Format B: unquoted 3-token whitespace (2016-01-04 20:00:00 46)
write.table(sleepstudy, file = file.path(td, "02_unquoted_3tok.txt"),
            row.names = FALSE, col.names = FALSE, quote = FALSE)
# Format C: 2-column CSV with CRLF (\r\n)
write.table(sleepstudy, file = file.path(td, "03_comma_crlf.csv"),
            sep = ",", eol = "\r\n", row.names = FALSE, col.names = FALSE, quote = FALSE)
# Format D: 3-column CSV (date,time,activity)
write.table(three_col_df, file = file.path(td, "04_three_col.csv"),
            sep = ",", row.names = FALSE, col.names = FALSE, quote = FALSE)
# Format E: Tab-separated TSV
write.table(sleepstudy, file = file.path(td, "05_tab.tsv"),
            sep = "\t", row.names = FALSE, col.names = FALSE, quote = FALSE)
# Format F: Semicolon-separated CSV
write.table(sleepstudy, file = file.path(td, "06_semicolon.csv"),
            sep = ";", row.names = FALSE, col.names = FALSE, quote = FALSE)
# Hidden dotfile & subdirectory should be ignored by C directory scanner
writeLines("not actigraphy data", file.path(td, ".hidden_ignore"))
dir.create(file.path(td, "nested_subdir"), showWarnings = FALSE)

res_1t <- nparACT_base_loop(td, SR = 4 / 60, threads = 1L)
res_4t <- nparACT_base_loop(td, SR = 4 / 60, threads = 4L)
assert_eq(res_1t, res_4t, "1-thread vs 4-thread loop determinism")
stopifnot(nrow(res_1t) == 6L, ncol(res_1t) == 8L)
expected_files <- c(
  "01_quoted_space.txt", "02_unquoted_3tok.txt", "03_comma_crlf.csv",
  "04_three_col.csv", "05_tab.tsv", "06_semicolon.csv"
)
assert_eq(res_1t$file, expected_files, "default filenames = TRUE column")
for (i in 1:6) {
  assert_eq(res_1t[i, -1], expected_fixed, paste("loop format row", i))
}

# filenames = FALSE restores classic 7-column / 9-column output
res_nofiles <- nparACT_base_loop(td, SR = 4 / 60, threads = 4L, filenames = FALSE)
stopifnot(nrow(res_nofiles) == 6L, ncol(res_nofiles) == 7L)
assert_eq(res_nofiles, res_4t[, -1], "filenames = FALSE matches metric columns")

res_flex_4t <- nparACT_flex_loop(td, SR = 4 / 60, minutes = 435, threads = 4L)
stopifnot(nrow(res_flex_4t) == 6L, ncol(res_flex_4t) == 10L)
assert_eq(res_flex_4t$file, expected_files, "flex_loop filenames column")
for (i in 1:6) {
  assert_eq(res_flex_4t[i, -1], rf_435, paste("flex_loop format row", i))
}
res_flex_nofiles <- nparACT_flex_loop(td, SR = 4 / 60, minutes = 435, threads = 2L, filenames = FALSE)
stopifnot(ncol(res_flex_nofiles) == 9L)
assert_eq(res_flex_nofiles, res_flex_4t[, -1], "flex_loop filenames = FALSE")
unlink(td, recursive = TRUE)

# 7b. Mixed-case/underscore filenames with distinct data + non-:00 seconds cache + per-worker GA reduction
td2 <- file.path(tempdir(), "nparact_collate_and_cache_dir")
unlink(td2, recursive = TRUE)
dir.create(td2, recursive = TRUE)

t_sec17 <- format(seq(as.POSIXct("2020-06-01 00:00:17", tz = "UTC"), by = 60, length.out = 2880),
                  "%Y-%m-%d %H:%M:%S")
tricky_names <- c("Subj_B.csv", "Subj_a.csv", "a_2.csv", "aa.csv")
for (idx in seq_along(tricky_names)) {
  act_v <- rep(day1_act * idx, 2)
  writeLines(paste0(t_sec17, ",", act_v), file.path(td2, tricky_names[idx]))
}
# Add 130 additional files to trigger the >= 128 86,400-second CHARSXP cache
for (k in 1:130) {
  writeLines(paste0(t_sec17, ",", rep(day1_act, 2)), file.path(td2, sprintf("z_%03d.csv", k)))
}

res_cache_1t <- nparACT_base_loop(td2, SR = 1 / 60, threads = 1L)
res_cache_4t <- nparACT_base_loop(td2, SR = 1 / 60, threads = 4L)
assert_eq(res_cache_1t, res_cache_4t, "134-file cache + openat 1t vs 4t parity")
stopifnot(all(res_cache_4t$L5_starttime == "00:00:17"))
stopifnot(all(res_cache_4t$M10_starttime == "10:00:17"))

# Verify each tricky filename row matches its exact scaled L5 (2 * idx)
for (idx in seq_along(tricky_names)) {
  row_i <- res_cache_4t[res_cache_4t$file == tricky_names[idx], ]
  assert_eq(row_i$L5, 2.0 * idx, paste("exact file-to-row match for", tricky_names[idx]))
}

# Verify thread-local grand-average plot accumulator determinism (1 thread vs 4 threads)
ga_1t <- .Call(nparACT:::C_nparact_loop, td2, 1 / 60, 1.0, TRUE, FALSE, 0L, TRUE, FALSE, 1L, TRUE)
ga_4t <- .Call(nparACT:::C_nparact_loop, td2, 1 / 60, 1.0, TRUE, FALSE, 0L, TRUE, FALSE, 4L, TRUE)
assert_eq(ga_1t[[1]], res_cache_4t, "want_plot = TRUE df matches want_plot = FALSE")
assert_eq(ga_1t[[2]], ga_4t[[2]], "per-worker GA hourly reduction 1t vs 4t")
stopifnot(length(ga_4t[[2]]) == 24L, all(is.finite(ga_4t[[2]])))
unlink(td2, recursive = TRUE)

# 8. Error handling checks
bad_na <- sleepstudy
bad_na[[2]][500] <- NA
assert_err(nparACT_base(bad_na, SR = 4 / 60), "must not contain NAs", "in-memory NA error")
assert_err(nparACT_base(sleepstudy[, 1, drop = FALSE], SR = 4 / 60), "correct format", "1-col format error")

empty_dir <- file.path(tempdir(), "nparact_empty_dir")
unlink(empty_dir, recursive = TRUE)
dir.create(empty_dir)
assert_err(nparACT_base_loop(empty_dir, SR = 4 / 60), "no files to be processed", "empty dir error")

na_dir <- file.path(tempdir(), "nparact_na_dir")
unlink(na_dir, recursive = TRUE)
dir.create(na_dir)
write.table(bad_na, file = file.path(na_dir, "bad.csv"), sep = ",", row.names = FALSE, col.names = FALSE)
assert_err(nparACT_base_loop(na_dir, SR = 4 / 60), "must not contain NAs", "file NA error")

unlink(empty_dir, recursive = TRUE)
unlink(na_dir, recursive = TRUE)

cat("All nparACT tests passed!\n")
