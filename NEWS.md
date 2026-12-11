# nparACT 0.10

* Rewrote the core computation and batch file-processing engine in native C (`src/nparact.c`) with multithreaded worker pools (`pthread` / Win32 threads), in-C directory scanning (`openat`/`fstatat` on POSIX, Unicode wide-char I/O on Windows), fused single-pass binning, extended-precision `O(1440)` prefix-sum sliding windows, and `O(1)` start-timestamp extraction.
* Removed runtime package dependencies (`data.table`, `lubridate`, `rlang`, `stringr`); `nparACT` now installs and runs with zero external `Imports` (`ggplot2` remains optional in `Suggests` when `plot = TRUE`).
* `nparACT_base_loop()` and `nparACT_flex_loop()` now include a leading `file` column by default (`filenames = TRUE`) so rows are unambiguously matched to files regardless of locale collation (`filenames = FALSE` restores the 7/9-column layout), and accept `threads` (default `getOption("nparACT.threads", 0L)`).
* Fixed CRAN v0.8's off-by-one `NA` padding quirk in `IS` (and 1-minute epoch `minaverage`) that accidentally dropped the final hour when recording duration was an exact multiple of 24 hours (pass `legacy_cran = TRUE` to reproduce CRAN v0.8 numbers).
* Fixed 3-column (`date`, `time`, `activity`) handling, R >= 4.3 midnight (`00:00:00`) timestamp formatting, `cutoff` filtering, and `plot = TRUE` alignment bugs.
