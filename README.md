
# nparACT

<!-- badges: start -->
<!-- badges: end -->

Computes interdaily stability (IS), intradaily variability (IV) & the relative amplitude (RA) from
actigraphy data as described in Blume et al. (2016) <doi: 10.1016/j.mex.2016.05.006> and 
van Someren et al. (1999) <doi: 10.3109/07420529908998724>. Additionally, it also computes L5
(i.e. the 5 hours with lowest average actigraphy amplitude) and M10 (the 10 hours with highest average amplitude)
as well as the respective start times. The flex versions will also compute the L-value for a user-defined
number of minutes. IS describes the strength of coupling of a rhythm to supposedly stable zeitgebers.
It varies between 0 (Gaussian Noise) and 1 for perfect IS. IV describes the fragmentation of a rhythm, i.e.
the frequency and extent of transitions between rest and activity. It is near 0 for a perfect sine wave,
about 2 for Gaussian noise and may be even higher when a definite ultradian period of about 2 hrs is present.
RA is the relative amplitude of a rhythm. Note that to obtain reliable results, actigraphy data should cover a reasonable number of days.

## Installation

You can install the CRAN version of nparACT like so:

``` r
install.packages("nparACT")
```

You can install the C-engine version of nparACT like so:

``` r
# Using pak:
pak::pak("luhann/nparACT@c-engine")

# Or using remotes:
remotes::install_github("luhann/nparACT@c-engine")
```

## Benchmark

Benchmarked against CRAN `nparACT` (`v0.9.1`) using the bundled `sleepstudy` dataset (11,520 rows per file, 2 days at 15-second epochs, `SR = 4/60`, `plot = FALSE`) on an Intel Core i7-8700 (6 cores / 12 threads, Linux):

| Workload | CRAN | C-engine (1 thread) | C-engine (12 threads) | Speedup (12T) |
| :--- | ---: | ---: | ---: | ---: |
| Single dataset in memory (`nparACT_base`) | ~220 ms | 0.042 ms | — | ~5,200x |
| 1,000 CSV files (`nparACT_base_loop`, 256 MB) | 224 s | 0.29 s | 0.050 s | ~4,500x |
| 1,000 TXT files (`nparACT_base_loop`, 279 MB) | 233 s | 0.29 s | 0.046 s | ~5,000x |
| 1,000,000 CSV files (262 GB, extrapolated)\* | ~70 hrs | ~4.8 min | ~50 s – 2 min | ~2,100–5,000x |

*\*CRAN 1M-file estimate includes its quadratic `data.frame` row-assignment overhead; C-engine 12-thread range spans warm RAM cache (~50 s) to NVMe SSD throughput (~2 min) using ~200 MB peak RAM.*
