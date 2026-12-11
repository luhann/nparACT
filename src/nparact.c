#define R_NO_REMAP
#include <R.h>
#include <Rinternals.h>
#include <R_ext/Rdynload.h>
#include <Rmath.h>

#include <ctype.h>
#include <errno.h>
#include <math.h>
#include <stdint.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>

#ifdef _WIN32
#define WIN32_LEAN_AND_MEAN
#include <windows.h>
#include <process.h>
#else
#include <dirent.h>
#include <fcntl.h>
#include <pthread.h>
#include <sys/stat.h>
#include <unistd.h>
#endif

/* Error codes returned by C workers (never call R API from worker threads!) */
enum {
  NPAR_OK = 0,
  NPAR_ERR_NA = 1,
  NPAR_ERR_FORMAT = 2,
  NPAR_ERR_IO = 3,
  NPAR_ERR_TOO_SHORT = 4,
  NPAR_ERR_OOM = 5
};

typedef struct {
  double IS;
  double IV;
  double RA;
  double L5;
  double M10;
  double Lflex;
  int L5_sec;
  int M10_sec;
  int Lflex_sec;
} NparResult;

/* Format seconds-since-midnight (0..86399) as "HH:MM:SS" into buf[9] */
static inline void format_hms(int sec, char buf[9]) {
  sec %= 86400;
  if (sec < 0) sec += 86400;
  int h = sec / 3600;
  int rem = sec % 3600;
  int m = rem / 60;
  int s = rem % 60;
  buf[0] = (char)('0' + (h / 10));
  buf[1] = (char)('0' + (h % 10));
  buf[2] = ':';
  buf[3] = (char)('0' + (m / 10));
  buf[4] = (char)('0' + (m % 10));
  buf[5] = ':';
  buf[6] = (char)('0' + (s / 10));
  buf[7] = (char)('0' + (s % 10));
  buf[8] = '\0';
}

/*
 * Parse time-of-day (HH:MM[:SS[.fff]]) from a date/time or time string.
 * Supports:
 *   "YYYY-MM-DD HH:MM:SS", "YYYY/MM/DD HH:MM:SS", "YYYY-MM-DDTHH:MM:SS",
 *   "YYYY-MM-DD HH:MM", "HH:MM:SS", "H:M:S", "YYYY-MM-DD" (-> 00:00:00),
 *   with optional surrounding quotes/whitespace and optional AM/PM.
 * Returns 0 on success, -1 on parse failure.
 */
static int parse_hms_seconds(const char *str, size_t len, int *out_sec) {
  const char *p = str;
  const char *end = str + len;

  while (p < end && (*p == ' ' || *p == '\t' || *p == '\r' || *p == '"' || *p == '\'')) p++;
  while (end > p && (end[-1] == ' ' || end[-1] == '\t' || end[-1] == '\r' || end[-1] == '"' || end[-1] == '\'')) end--;
  if (p >= end) return -1;

  /* Locate colon if any */
  const char *colon1 = NULL;
  for (const char *q = p; q < end; ++q) {
    if (*q == ':') {
      colon1 = q;
      break;
    }
  }

  if (!colon1) {
    /* Check if date-only string like YYYY-MM-DD or YYYY/MM/DD */
    int digits = 0, seps = 0;
    for (const char *q = p; q < end; ++q) {
      if (*q >= '0' && *q <= '9') digits++;
      else if (*q == '-' || *q == '/' || *q == '.') seps++;
      else return -1;
    }
    if (digits >= 6 && seps == 2) {
      *out_sec = 0;
      return 0;
    }
    return -1;
  }

  /* Walk back from colon1 across hour digits */
  const char *h_start = colon1;
  while (h_start > p && h_start[-1] >= '0' && h_start[-1] <= '9') h_start--;
  if (h_start == colon1 || (colon1 - h_start) > 2) return -1;
  /* Before h_start must be start-of-string, space, 'T', or 't' */
  if (h_start > p) {
    char prev = h_start[-1];
    if (prev != ' ' && prev != '\t' && prev != 'T' && prev != 't') return -1;
  }

  int hh = 0;
  for (const char *q = h_start; q < colon1; ++q) hh = hh * 10 + (*q - '0');

  const char *q = colon1 + 1;
  if (q >= end || *q < '0' || *q > '9') return -1;
  int mm = 0, m_digits = 0;
  while (q < end && *q >= '0' && *q <= '9' && m_digits < 2) {
    mm = mm * 10 + (*q - '0');
    q++;
    m_digits++;
  }

  int ss = 0;
  if (q < end && *q == ':') {
    q++;
    if (q >= end || *q < '0' || *q > '9') return -1;
    int s_digits = 0;
    while (q < end && *q >= '0' && *q <= '9' && s_digits < 2) {
      ss = ss * 10 + (*q - '0');
      q++;
      s_digits++;
    }
    /* Optional fractional seconds .fff */
    if (q < end && *q == '.') {
      q++;
      if (q < end && *q >= '5' && *q <= '9') ss++;
      while (q < end && *q >= '0' && *q <= '9') q++;
    }
  }

  /* Optional AM/PM */
  while (q < end && (*q == ' ' || *q == '\t')) q++;
  if (q + 2 <= end) {
    if ((q[0] == 'P' || q[0] == 'p') && (q[1] == 'M' || q[1] == 'm')) {
      if (hh < 12) hh += 12;
    } else if ((q[0] == 'A' || q[0] == 'a') && (q[1] == 'M' || q[1] == 'm')) {
      if (hh == 12) hh = 0;
    }
  }

  if (hh < 0 || hh > 24 || mm < 0 || mm > 59 || ss < 0 || ss > 60) return -1;
  *out_sec = (hh * 3600 + mm * 60 + ss) % 86400;
  return 0;
}

/*
 * Fast locale-independent ASCII double parser (avoids glibc strtod locale lock contention).
 * Rejects empty strings, "NA", "NaN", "Inf", or trailing garbage.
 * Returns 0 on success, -1 on invalid/NA.
 */
static inline int fast_parse_double(const char *start, const char *end, double *out_val) {
  while (start < end && (*start == ' ' || *start == '\t' || *start == '\r')) start++;
  while (end > start && (end[-1] == ' ' || end[-1] == '\t' || end[-1] == '\r')) end--;
  if (end - start >= 2 && ((*start == '"' && end[-1] == '"') || (*start == '\'' && end[-1] == '\''))) {
    start++;
    end--;
    while (start < end && (*start == ' ' || *start == '\t')) start++;
    while (end > start && (end[-1] == ' ' || end[-1] == '\t')) end--;
  }
  if (start >= end) return -1;

  const char *p = start;
  int neg = 0;
  if (*p == '-') {
    neg = 1;
    p++;
  } else if (*p == '+') {
    p++;
  }
  if (p >= end) return -1;

  uint64_t mant = 0;
  int digits = 0;
  int frac_digits = 0;

  while (p < end && *p >= '0' && *p <= '9') {
    if (digits < 18) {
      mant = mant * 10 + (uint64_t)(*p - '0');
      digits++;
    } else {
      goto fallback_strtod;
    }
    p++;
  }

  if (p < end && *p == '.') {
    p++;
    while (p < end && *p >= '0' && *p <= '9') {
      if (digits < 18) {
        mant = mant * 10 + (uint64_t)(*p - '0');
        digits++;
        frac_digits++;
      } else {
        goto fallback_strtod;
      }
      p++;
    }
  }

  if (digits == 0) return -1;

  if (p == end) {
    static const double pow10_inv[19] = {
      1.0, 1e-1, 1e-2, 1e-3, 1e-4, 1e-5, 1e-6, 1e-7, 1e-8, 1e-9,
      1e-10, 1e-11, 1e-12, 1e-13, 1e-14, 1e-15, 1e-16, 1e-17, 1e-18
    };
    double val = (double)mant * pow10_inv[frac_digits];
    *out_val = neg ? -val : val;
    return 0;
  }

  if (*p != 'e' && *p != 'E') return -1;

fallback_strtod: {
    size_t n = (size_t)(end - start);
    if (n >= 127) return -1;
    char tmp[128];
    memcpy(tmp, start, n);
    tmp[n] = '\0';
    char *ep = NULL;
    double val = strtod(tmp, &ep);
    if (ep != tmp + n || !isfinite(val)) return -1;
    *out_val = val;
    return 0;
  }
}

/*
 * Core actigraphy computation on a raw numeric (double or int) activity array.
 * Optional scratch arrays `min_buf` (size >= b) and `hrs_buf` (size >= n_hrs)
 * can be passed by worker threads to avoid per-file heap allocations.
 */
static int nparact_compute_core(
    const double *act_dbl,
    const int *act_int,
    size_t a_raw,
    double SR,
    double cutoff,
    int fulldays,
    int has_flex,
    int flex_minutes,
    int t0_sec,
    int legacy_cran,
    double *out_hravg,
    double *out_minavg,
    double **min_buf_ptr,
    size_t *min_cap_ptr,
    double **hrs_buf_ptr,
    size_t *hrs_cap_ptr,
    double **out_hrs_ptr,
    size_t *out_nhrs_ptr,
    size_t *out_a_cut,
    NparResult *res) {

  if (a_raw == 0) return NPAR_ERR_TOO_SHORT;

  /* 1. Check all raw rows for NA/NaN (matches original pre-cut NA validation) */
  if (act_dbl) {
    for (size_t i = 0; i < a_raw; ++i) {
      if (ISNAN(act_dbl[i])) return NPAR_ERR_NA;
    }
  } else {
    for (size_t i = 0; i < a_raw; ++i) {
      if (act_int[i] == NA_INTEGER) return NPAR_ERR_NA;
    }
  }

  double e = SR * 60.0;          /* samples per minute */
  double m = 60.0 * e;           /* samples per hour */
  double day_samp_d = 1440.0 * e;

  size_t a = a_raw;
  if (fulldays) {
    size_t full_days = (size_t)floor(((double)a_raw + 1e-9) / day_samp_d);
    if (full_days == 0) return NPAR_ERR_TOO_SHORT;
    a = (size_t)llround(day_samp_d * (double)full_days);
    if (a > a_raw) a = a_raw;
  }
  if (out_a_cut) *out_a_cut = a;

  size_t b = (size_t)floor(((double)a + 1e-9) / e);
  size_t n_hrs = (size_t)floor(((double)a + 1e-9) / m);
  if (b == 0 || n_hrs < 2) return NPAR_ERR_TOO_SHORT;

  /* Ensure scratch buffers for data_min (b) and data_hrs (n_hrs) */
  int own_min = 0, own_hrs = 0;
  double *data_min = NULL;
  double *data_hrs = NULL;

  if (min_buf_ptr && min_cap_ptr) {
    if (*min_cap_ptr < b) {
      double *nb = (double *)realloc(*min_buf_ptr, b * sizeof(double));
      if (!nb) return NPAR_ERR_OOM;
      *min_buf_ptr = nb;
      *min_cap_ptr = b;
    }
    data_min = *min_buf_ptr;
  } else {
    data_min = (double *)malloc(b * sizeof(double));
    if (!data_min) return NPAR_ERR_OOM;
    own_min = 1;
  }

  if (hrs_buf_ptr && hrs_cap_ptr) {
    if (*hrs_cap_ptr < n_hrs) {
      double *nb = (double *)realloc(*hrs_buf_ptr, n_hrs * sizeof(double));
      if (!nb) {
        if (own_min) free(data_min);
        return NPAR_ERR_OOM;
      }
      *hrs_buf_ptr = nb;
      *hrs_cap_ptr = n_hrs;
    }
    data_hrs = *hrs_buf_ptr;
  } else {
    data_hrs = (double *)malloc(n_hrs * sizeof(double));
    if (!data_hrs) {
      if (own_min) free(data_min);
      return NPAR_ERR_OOM;
    }
    own_hrs = 1;
  }

  /* 2. Single-pass fused cutoff filter + minute means + hourly means */
  double e_round = round(e);
  int int_epoch = (e_round >= 1.0 && fabs(e - e_round) < 1e-9);

  if (int_epoch) {
    size_t ei = (size_t)llround(e_round);
    double inv_ei = 1.0 / (double)ei;
    double inv_mi = 1.0 / (double)(60 * ei);

    if (ei == 1) {
      if (act_dbl) {
        for (size_t d = 0; d < b; ++d) {
          double v = act_dbl[d];
          data_min[d] = (v < cutoff) ? 0.0 : v;
        }
      } else {
        for (size_t d = 0; d < b; ++d) {
          double v = (double)act_int[d];
          data_min[d] = (v < cutoff) ? 0.0 : v;
        }
      }
      for (size_t h = 0; h < n_hrs; ++h) {
        const double *mp = data_min + h * 60;
        double hsum = 0.0;
        for (size_t k = 0; k < 60; ++k) hsum += mp[k];
        data_hrs[h] = hsum * (1.0 / 60.0);
      }
    } else {
      size_t idx = 0;
      size_t h_idx = 0;
      size_t min_in_hr = 0;
      double hr_raw_sum = 0.0;

      if (act_dbl) {
        for (size_t d = 0; d < b; ++d) {
          double msum = 0.0;
          for (size_t s = 0; s < ei; ++s) {
            double v = act_dbl[idx + s];
            if (v < cutoff) v = 0.0;
            msum += v;
          }
          idx += ei;
          data_min[d] = msum * inv_ei;
          hr_raw_sum += msum;
          if (++min_in_hr == 60) {
            if (h_idx < n_hrs) data_hrs[h_idx++] = hr_raw_sum * inv_mi;
            hr_raw_sum = 0.0;
            min_in_hr = 0;
          }
        }
      } else {
        for (size_t d = 0; d < b; ++d) {
          double msum = 0.0;
          for (size_t s = 0; s < ei; ++s) {
            double v = (double)act_int[idx + s];
            if (v < cutoff) v = 0.0;
            msum += v;
          }
          idx += ei;
          data_min[d] = msum * inv_ei;
          hr_raw_sum += msum;
          if (++min_in_hr == 60) {
            if (h_idx < n_hrs) data_hrs[h_idx++] = hr_raw_sum * inv_mi;
            hr_raw_sum = 0.0;
            min_in_hr = 0;
          }
        }
      }
    }
  } else {
    /* Fallback for non-integer samples-per-minute (e.g. 2-minute epochs SR = 1/120) */
    for (size_t d = 0; d < b; ++d) {
      size_t s0 = (size_t)floor((double)d * e);
      size_t s1 = (size_t)floor((double)(d + 1) * e);
      if (s1 > a) s1 = a;
      if (s1 <= s0) s1 = s0 + 1;
      double msum = 0.0;
      for (size_t s = s0; s < s1; ++s) {
        double v = act_dbl ? act_dbl[s] : (double)act_int[s];
        if (v < cutoff) v = 0.0;
        msum += v;
      }
      data_min[d] = msum / (double)(s1 - s0);
    }
    for (size_t h = 0; h < n_hrs; ++h) {
      size_t s0 = (size_t)floor((double)h * m);
      size_t s1 = (size_t)floor((double)(h + 1) * m);
      if (s1 > a) s1 = a;
      if (s1 <= s0) s1 = s0 + 1;
      double hsum = 0.0;
      for (size_t s = s0; s < s1; ++s) {
        double v = act_dbl ? act_dbl[s] : (double)act_int[s];
        if (v < cutoff) v = 0.0;
        hsum += v;
      }
      data_hrs[h] = hsum / (double)(s1 - s0);
    }
  }

  /* 3. IS & IV calculation */
  double sum_hrs = 0.0;
  for (size_t j = 0; j < n_hrs; ++j) sum_hrs += data_hrs[j];
  double mean_all = sum_hrs / (double)n_hrs;

  double hr_sum24[24] = {0.0};
  size_t hr_cnt24[24] = {0};
  size_t n_hrs_for_is = n_hrs;
  if (legacy_cran && (n_hrs % 24 == 0)) {
    /* Legacy CRAN v0.8 quirk: data_hrs3[s * 24] <- NA dropped the final hour */
    n_hrs_for_is = n_hrs - 1;
  }
  for (size_t j = 0; j < n_hrs_for_is; ++j) {
    size_t h = j % 24;
    hr_sum24[h] += data_hrs[j];
    hr_cnt24[h]++;
  }

  double is_num_sum = 0.0;
  for (int h = 0; h < 24; ++h) {
    if (hr_cnt24[h] > 0) {
      double diff = (hr_sum24[h] / (double)hr_cnt24[h]) - mean_all;
      is_num_sum += diff * diff;
    }
  }

  double is_denom = 0.0;
  for (size_t j = 0; j < n_hrs; ++j) {
    double diff = data_hrs[j] - mean_all;
    is_denom += diff * diff;
  }

  double iv_num = 0.0;
  for (size_t k = 1; k < n_hrs; ++k) {
    double diff = data_hrs[k] - data_hrs[k - 1];
    iv_num += diff * diff;
  }

  if (is_denom == 0.0) {
    res->IS = NA_REAL;
    res->IV = NA_REAL;
  } else {
    res->IS = Rf_fround(((double)n_hrs * is_num_sum) / (24.0 * is_denom), 2.0);
    res->IV = Rf_fround(((double)n_hrs * iv_num) / ((double)(n_hrs - 1) * is_denom), 2.0);
  }

  /* 4. 24h minute-wise average profile (1440 values) */
  double min_sum1440[1440] = {0.0};
  size_t min_cnt1440[1440] = {0};
  size_t b_for_minavg = b;
  if (legacy_cran && (a % 1440 == 0) && (a == b)) {
    b_for_minavg = b - 1;
  }
  for (size_t d = 0; d < b_for_minavg; ++d) {
    size_t m_idx = d % 1440;
    min_sum1440[m_idx] += data_min[d];
    min_cnt1440[m_idx]++;
  }

  double minavg[1440];
  for (int i = 0; i < 1440; ++i) {
    minavg[i] = (min_cnt1440[i] > 0) ? (min_sum1440[i] / (double)min_cnt1440[i]) : NA_REAL;
    if (out_minavg) out_minavg[i] = minavg[i];
  }

  /* Optional clock-aligned 24h hourly grand average for *_loop plotting */
  if (out_hravg) {
    int start_hour = (t0_sec / 3600) % 24;
    if (start_hour < 0) start_hour += 24;
    for (int i = 0; i < 24; ++i) {
      double s60 = 0.0;
      int cnt60 = 0;
      for (int k = 0; k < 60; ++k) {
        double v = minavg[i * 60 + k];
        if (!ISNAN(v)) {
          s60 += v;
          cnt60++;
        }
      }
      int clock_h = (start_hour + i) % 24;
      out_hravg[clock_h] = (cnt60 > 0) ? (s60 / (double)cnt60) : NA_REAL;
    }
  }

  /* 5. Extended-precision O(1440) prefix sum for L5 (300), M10 (600), and Lflex */
  long double cs_val[2881];
  int cs_cnt[2881];
  cs_val[0] = 0.0L;
  cs_cnt[0] = 0;
  for (int rep = 0; rep < 2; ++rep) {
    for (int i = 0; i < 1440; ++i) {
      int idx = rep * 1440 + i;
      double v = minavg[i];
      if (!ISNAN(v)) {
        cs_val[idx + 1] = cs_val[idx] + (long double)v;
        cs_cnt[idx + 1] = cs_cnt[idx] + 1;
      } else {
        cs_val[idx + 1] = cs_val[idx];
        cs_cnt[idx + 1] = cs_cnt[idx];
      }
    }
  }

  double min_L5 = R_PosInf;
  int argmin_L5 = 0;
  double max_M10 = R_NegInf;
  int argmax_M10 = 0;

  for (int l = 0; l < 1440; ++l) {
    int c5 = cs_cnt[l + 300] - cs_cnt[l];
    if (c5 > 0) {
      double m5 = (double)((cs_val[l + 300] - cs_val[l]) / (long double)c5);
      if (m5 < min_L5) {
        min_L5 = m5;
        argmin_L5 = l;
      }
    }
    int c10 = cs_cnt[l + 600] - cs_cnt[l];
    if (c10 > 0) {
      double m10 = (double)((cs_val[l + 600] - cs_val[l]) / (long double)c10);
      if (m10 > max_M10) {
        max_M10 = m10;
        argmax_M10 = l;
      }
    }
  }

  res->L5 = isfinite(min_L5) ? Rf_fround(min_L5, 2.0) : NA_REAL;
  res->M10 = isfinite(max_M10) ? Rf_fround(max_M10, 2.0) : NA_REAL;
  res->RA = (isfinite(res->L5) && isfinite(res->M10) && (res->M10 + res->L5) != 0.0)
                ? Rf_fround((res->M10 - res->L5) / (res->M10 + res->L5), 2.0)
                : NA_REAL;
  res->L5_sec = (t0_sec + argmin_L5 * 60) % 86400;
  res->M10_sec = (t0_sec + argmax_M10 * 60) % 86400;

  if (has_flex) {
    int w = flex_minutes;
    double min_Lf = R_PosInf;
    int argmin_Lf = 0;
    for (int o = 0; o < 1440; ++o) {
      int cf = cs_cnt[o + w] - cs_cnt[o];
      if (cf > 0) {
        double mf = (double)((cs_val[o + w] - cs_val[o]) / (long double)cf);
        if (mf < min_Lf) {
          min_Lf = mf;
          argmin_Lf = o;
        }
      }
    }
    res->Lflex = isfinite(min_Lf) ? Rf_fround(min_Lf, 2.0) : NA_REAL;
    res->Lflex_sec = (t0_sec + argmin_Lf * 60) % 86400;
  } else {
    res->Lflex = NA_REAL;
    res->Lflex_sec = 0;
  }

  if (out_hrs_ptr && out_nhrs_ptr) {
    /* Transfer ownership of data_hrs to caller for plotting */
    if (own_hrs) {
      *out_hrs_ptr = data_hrs;
      *out_nhrs_ptr = n_hrs;
      own_hrs = 0;
    } else {
      double *cpy = (double *)malloc(n_hrs * sizeof(double));
      if (!cpy) {
        if (own_min) free(data_min);
        return NPAR_ERR_OOM;
      }
      memcpy(cpy, data_hrs, n_hrs * sizeof(double));
      *out_hrs_ptr = cpy;
      *out_nhrs_ptr = n_hrs;
    }
  }

  if (own_min) free(data_min);
  if (own_hrs) free(data_hrs);
  return NPAR_OK;
}

/*
 * Parse the first non-empty line of an actigraphy file to detect:
 *   - delimiter (',', ';', '\t', or ' ' for general whitespace)
 *   - column count (must be 2 or 3)
 *   - row 1's timestamp in seconds-since-midnight (t0_sec)
 *   - row 1's numeric activity value (val0)
 */
static int parse_first_line(
    const char *line_start,
    const char *line_end,
    char *out_delim,
    int *out_ncols,
    int *out_t0_sec,
    double *out_val0) {

  /* Count unquoted candidate delimiters on line 1 */
  int n_comma = 0, n_semi = 0, n_tab = 0;
  int in_quote = 0;
  char qchar = '\0';
  for (const char *q = line_start; q < line_end; ++q) {
    char c = *q;
    if (in_quote) {
      if (c == qchar) in_quote = 0;
    } else if (c == '"' || c == '\'') {
      in_quote = 1;
      qchar = c;
    } else if (c == ',') {
      n_comma++;
    } else if (c == ';') {
      n_semi++;
    } else if (c == '\t') {
      n_tab++;
    }
  }

  char delim = ' ';
  if (n_comma > 0 && n_comma >= n_semi && n_comma >= n_tab) delim = ',';
  else if (n_semi > 0 && n_semi >= n_tab) delim = ';';
  else if (n_tab > 0) delim = '\t';

  const char *tok_s[4];
  const char *tok_e[4];
  int ncols = 0;

  if (delim != ' ') {
    const char *f_start = line_start;
    in_quote = 0;
    for (const char *q = line_start; q <= line_end; ++q) {
      char c = (q < line_end) ? *q : delim;
      if (q < line_end && (c == '"' || c == '\'')) {
        if (!in_quote) {
          in_quote = 1;
          qchar = c;
        } else if (c == qchar) {
          in_quote = 0;
        }
      } else if (!in_quote && c == delim) {
        if (ncols >= 4) return NPAR_ERR_FORMAT;
        tok_s[ncols] = f_start;
        tok_e[ncols] = q;
        ncols++;
        f_start = q + 1;
      }
    }
  } else {
    /* Whitespace-delimited, keeping quoted tokens together */
    const char *q = line_start;
    while (q < line_end) {
      while (q < line_end && (*q == ' ' || *q == '\t' || *q == '\r')) q++;
      if (q >= line_end) break;
      if (ncols >= 4) return NPAR_ERR_FORMAT;
      if (*q == '"' || *q == '\'') {
        char qc = *q++;
        tok_s[ncols] = q;
        while (q < line_end && *q != qc) q++;
        tok_e[ncols] = q;
        if (q < line_end) q++;
      } else {
        tok_s[ncols] = q;
        while (q < line_end && *q != ' ' && *q != '\t' && *q != '\r') q++;
        tok_e[ncols] = q;
      }
      ncols++;
    }
  }

  if (ncols != 2 && ncols != 3) return NPAR_ERR_FORMAT;

  int time_col = (ncols == 2) ? 0 : 1;
  if (parse_hms_seconds(tok_s[time_col], (size_t)(tok_e[time_col] - tok_s[time_col]), out_t0_sec) != 0) {
    return NPAR_ERR_FORMAT;
  }

  if (fast_parse_double(tok_s[ncols - 1], tok_e[ncols - 1], out_val0) != 0) {
    return NPAR_ERR_NA;
  }

  *out_delim = delim;
  *out_ncols = ncols;
  return NPAR_OK;
}

/* Thread-local reusable workspace for zero-malloc per-file batch execution */
typedef struct {
  char *file_buf;
  size_t file_cap;
  double *act_buf;
  size_t act_cap;
  double *min_buf;
  size_t min_cap;
  double *hrs_buf;
  size_t hrs_cap;
} WorkerScratch;

static void scratch_init(WorkerScratch *ws) {
  memset(ws, 0, sizeof(*ws));
}

static void scratch_free(WorkerScratch *ws) {
  free(ws->file_buf);
  free(ws->act_buf);
  free(ws->min_buf);
  free(ws->hrs_buf);
}

/* Read entire file into ws->file_buf (uses openat when dir_fd >= 0 on POSIX) */
static int read_entire_file(int dir_fd, const char *filepath, WorkerScratch *ws, size_t *out_size) {
#ifdef _WIN32
  (void)dir_fd;
  FILE *fp = NULL;
  wchar_t wstack[1024];
  int wlen = MultiByteToWideChar(CP_UTF8, 0, filepath, -1, NULL, 0);
  if (wlen > 0) {
    wchar_t *wpath = ((size_t)wlen <= 1024) ? wstack : (wchar_t *)malloc((size_t)wlen * sizeof(wchar_t));
    if (wpath) {
      MultiByteToWideChar(CP_UTF8, 0, filepath, -1, wpath, wlen);
      fp = _wfopen(wpath, L"rb");
      if (wpath != wstack) free(wpath);
    }
  }
  if (!fp) fp = fopen(filepath, "rb");
  if (!fp) return NPAR_ERR_IO;
  if (fseek(fp, 0, SEEK_END) != 0) { fclose(fp); return NPAR_ERR_IO; }
  long fsz = ftell(fp);
  if (fsz < 0) { fclose(fp); return NPAR_ERR_IO; }
  rewind(fp);
  size_t sz = (size_t)fsz;
  if (ws->file_cap < sz + 1) {
    size_t ncap = sz + 1 < 65536 ? 65536 : sz + 1;
    char *nb = (char *)realloc(ws->file_buf, ncap);
    if (!nb) { fclose(fp); return NPAR_ERR_OOM; }
    ws->file_buf = nb;
    ws->file_cap = ncap;
  }
  size_t rd = fread(ws->file_buf, 1, sz, fp);
  fclose(fp);
  if (rd != sz) return NPAR_ERR_IO;
  ws->file_buf[sz] = '\0';
  *out_size = sz;
  return NPAR_OK;
#else
  int fd = (dir_fd >= 0) ? openat(dir_fd, filepath, O_RDONLY) : open(filepath, O_RDONLY);
  if (fd < 0) return NPAR_ERR_IO;
  struct stat st;
  if (fstat(fd, &st) != 0) {
    close(fd);
    return NPAR_ERR_IO;
  }
  size_t sz = (size_t)st.st_size;
  if (ws->file_cap < sz + 1) {
    size_t ncap = sz + 1 < 262144 ? 262144 : sz + 1;
    char *nb = (char *)realloc(ws->file_buf, ncap);
    if (!nb) {
      close(fd);
      return NPAR_ERR_OOM;
    }
    ws->file_buf = nb;
    ws->file_cap = ncap;
  }
  size_t total = 0;
  while (total < sz) {
    ssize_t r = read(fd, ws->file_buf + total, sz - total);
    if (r < 0) {
      if (errno == EINTR) continue;
      close(fd);
      return NPAR_ERR_IO;
    }
    if (r == 0) break;
    total += (size_t)r;
  }
  close(fd);
  ws->file_buf[total] = '\0';
  *out_size = total;
  return NPAR_OK;
#endif
}

/* Parse an actigraphy text/CSV file and run core computation */
static int process_single_file(
    int dir_fd,
    const char *filepath,
    double SR,
    double cutoff,
    int fulldays,
    int has_flex,
    int flex_minutes,
    int legacy_cran,
    double *out_hravg,
    WorkerScratch *ws,
    NparResult *res) {

  size_t fsize = 0;
  int rc = read_entire_file(dir_fd, filepath, ws, &fsize);
  if (rc != NPAR_OK) return rc;

  const char *p = ws->file_buf;
  const char *buf_end = p + fsize;

  /* Skip optional UTF-8 BOM */
  if (fsize >= 3 && (unsigned char)p[0] == 0xEF && (unsigned char)p[1] == 0xBB && (unsigned char)p[2] == 0xBF) {
    p += 3;
  }

  /* Ensure initial activity capacity */
  if (ws->act_cap < 16384) {
    double *nb = (double *)realloc(ws->act_buf, 16384 * sizeof(double));
    if (!nb) return NPAR_ERR_OOM;
    ws->act_buf = nb;
    ws->act_cap = 16384;
  }

  size_t n_rows = 0;
  char delim = ' ';
  int ncols = 0;
  int t0_sec = 0;
  int first_done = 0;

  while (p < buf_end) {
    const char *nl = (const char *)memchr(p, '\n', (size_t)(buf_end - p));
    const char *line_end = nl ? nl : buf_end;
    const char *next_p = nl ? (nl + 1) : buf_end;

    /* Trim trailing \r and spaces */
    while (line_end > p && (line_end[-1] == '\r' || line_end[-1] == ' ' || line_end[-1] == '\t')) {
      line_end--;
    }
    const char *ls = p;
    while (ls < line_end && (*ls == ' ' || *ls == '\t')) ls++;
    p = next_p;
    if (ls >= line_end) continue; /* blank line */

    double val = 0.0;
    if (!first_done) {
      rc = parse_first_line(ls, line_end, &delim, &ncols, &t0_sec, &val);
      if (rc != NPAR_OK) return rc;
      first_done = 1;
    } else {
      /* Fast backwards scan from line_end to final delimiter */
      const char *q = line_end;
      if (delim != ' ') {
        while (q > ls && q[-1] != delim) q--;
        if (q == ls) return NPAR_ERR_FORMAT;
        if (fast_parse_double(q, line_end, &val) != 0) return NPAR_ERR_NA;
      } else {
        const char *tok_end = line_end;
        if (tok_end > ls && (tok_end[-1] == '"' || tok_end[-1] == '\'')) {
          char qc = tok_end[-1];
          q = tok_end - 1;
          while (q > ls && q[-1] != qc) q--;
          if (q <= ls + 1 || (q[-2] != ' ' && q[-2] != '\t')) return NPAR_ERR_FORMAT;
          if (fast_parse_double(q, tok_end - 1, &val) != 0) return NPAR_ERR_NA;
        } else {
          while (q > ls && q[-1] != ' ' && q[-1] != '\t') q--;
          if (q == ls) return NPAR_ERR_FORMAT;
          if (fast_parse_double(q, tok_end, &val) != 0) return NPAR_ERR_NA;
        }
      }
    }

    if (n_rows == ws->act_cap) {
      size_t ncap = ws->act_cap * 2;
      double *nb = (double *)realloc(ws->act_buf, ncap * sizeof(double));
      if (!nb) return NPAR_ERR_OOM;
      ws->act_buf = nb;
      ws->act_cap = ncap;
    }
    ws->act_buf[n_rows++] = val;
  }

  if (!first_done || n_rows == 0) return NPAR_ERR_TOO_SHORT;

  return nparact_compute_core(
      ws->act_buf, NULL, n_rows, SR, cutoff, fulldays,
      has_flex, flex_minutes, t0_sec, legacy_cran,
      out_hravg, NULL,
      &ws->min_buf, &ws->min_cap,
      &ws->hrs_buf, &ws->hrs_cap,
      NULL, NULL, NULL, res);
}

/* Shared batch job context for thread pool */
typedef struct {
  const char *dir_path;
  size_t dir_len;
  int dir_fd;
  const char **file_names;
  size_t n_files;
  double SR;
  double cutoff;
  int fulldays;
  int has_flex;
  int flex_minutes;
  int legacy_cran;
  int want_plot;
  NparResult *results;
#ifdef _WIN32
  volatile LONG next_idx;
  volatile LONG abort_code;
  volatile LONG abort_file_idx;
#else
  size_t next_idx;
  int abort_code;
  size_t abort_file_idx;
#endif
} BatchJob;

/* Per-worker thread context (avoids shared plot buffers & false sharing) */
typedef struct {
  BatchJob *job;
  double ga_sum[24];
  size_t ga_cnt[24];
} WorkerSlot;

static void run_worker_loop(WorkerSlot *slot) {
  BatchJob *job = slot->job;
  WorkerScratch ws;
  scratch_init(&ws);

  char path_stack[4096];
  char *path_heap = NULL;
  size_t path_heap_cap = 0;

  const size_t chunk = (job->n_files >= 1024) ? 16 : 1;

  for (;;) {
#ifdef _WIN32
    if (InterlockedCompareExchange(&job->abort_code, 0, 0) != 0) break;
    LONG start_l = InterlockedExchangeAdd(&job->next_idx, (LONG)chunk);
    size_t start = (size_t)start_l;
#else
    if (__atomic_load_n(&job->abort_code, __ATOMIC_RELAXED) != 0) break;
    size_t start = __atomic_fetch_add(&job->next_idx, chunk, __ATOMIC_RELAXED);
#endif
    if (start >= job->n_files) break;
    size_t end = start + chunk;
    if (end > job->n_files) end = job->n_files;

    for (size_t i = start; i < end; ++i) {
      const char *fname = job->file_names[i];
      const char *open_target = fname;

      if (job->dir_fd < 0 && job->dir_len > 0) {
        size_t flen = strlen(fname);
        size_t need = job->dir_len + 1 + flen + 1;
        char *dst = path_stack;
        if (need > sizeof(path_stack)) {
          if (path_heap_cap < need) {
            char *nb = (char *)realloc(path_heap, need);
            if (!nb) {
#ifdef _WIN32
              if (InterlockedCompareExchange(&job->abort_code, NPAR_ERR_OOM, 0) == 0)
                InterlockedExchange(&job->abort_file_idx, (LONG)i);
#else
              int expected = 0;
              if (__atomic_compare_exchange_n(&job->abort_code, &expected, NPAR_ERR_OOM, 0, __ATOMIC_RELAXED, __ATOMIC_RELAXED))
                __atomic_store_n(&job->abort_file_idx, i, __ATOMIC_RELAXED);
#endif
              goto done;
            }
            path_heap = nb;
            path_heap_cap = need;
          }
          dst = path_heap;
        }
        memcpy(dst, job->dir_path, job->dir_len);
        dst[job->dir_len] = '/';
        memcpy(dst + job->dir_len + 1, fname, flen + 1);
        open_target = dst;
      }

      NparResult local_res;
      double local_hravg[24];
      int rc = process_single_file(
          job->dir_fd, open_target, job->SR, job->cutoff, job->fulldays,
          job->has_flex, job->flex_minutes, job->legacy_cran,
          job->want_plot ? local_hravg : NULL, &ws, &local_res);

      if (rc == NPAR_OK) {
        job->results[i] = local_res;
        if (job->want_plot) {
          for (int h = 0; h < 24; ++h) {
            if (!ISNAN(local_hravg[h])) {
              slot->ga_sum[h] += local_hravg[h];
              slot->ga_cnt[h]++;
            }
          }
        }
      } else {
#ifdef _WIN32
        if (InterlockedCompareExchange(&job->abort_code, rc, 0) == 0)
          InterlockedExchange(&job->abort_file_idx, (LONG)i);
#else
        int expected = 0;
        if (__atomic_compare_exchange_n(&job->abort_code, &expected, rc, 0, __ATOMIC_RELAXED, __ATOMIC_RELAXED))
          __atomic_store_n(&job->abort_file_idx, i, __ATOMIC_RELAXED);
#endif
        goto done;
      }
    }
  }

done:
  free(path_heap);
  scratch_free(&ws);
}

#ifdef _WIN32
static unsigned __stdcall win_worker_entry(void *arg) {
  run_worker_loop((WorkerSlot *)arg);
  return 0;
}
#else
static void *posix_worker_entry(void *arg) {
  run_worker_loop((WorkerSlot *)arg);
  return NULL;
}
#endif

static int detect_num_threads(int requested, size_t n_files) {
  int n_cpus = 1;
#ifdef _WIN32
  SYSTEM_INFO sysinfo;
  GetSystemInfo(&sysinfo);
  if (sysinfo.dwNumberOfProcessors > 0) n_cpus = (int)sysinfo.dwNumberOfProcessors;
#else
  long n = sysconf(_SC_NPROCESSORS_ONLN);
  if (n > 0) n_cpus = (int)n;
#endif
  int nt = (requested > 0) ? requested : n_cpus;
  if (nt < 1) nt = 1;
  if ((size_t)nt > n_files) nt = (int)n_files;
  return nt;
}

static void raise_npar_error(int err_code, const char *ctx_file) {
  switch (err_code) {
    case NPAR_ERR_NA:
      Rf_error("Please check your data! It must not contain NAs");
      break;
    case NPAR_ERR_FORMAT:
      Rf_error("Oops, your data does not seem to have the correct format.");
      break;
    case NPAR_ERR_TOO_SHORT:
      Rf_error("Insufficient actigraphy data to compute non-parametric measures.");
      break;
    case NPAR_ERR_OOM:
      Rf_error("Out of memory while processing actigraphy data.");
      break;
    case NPAR_ERR_IO:
    default:
      if (ctx_file) Rf_error("Failed to read actigraphy file: %s", ctx_file);
      else Rf_error("Failed to process actigraphy data.");
      break;
  }
}

/* Return an interned "HH:MM:SS" CHARSXP, lazily cached across all 86,400 seconds of the day */
static inline SEXP get_hms_charsxp(int sec, SEXP cache_vec) {
  char buf[9];
  sec %= 86400;
  if (sec < 0) sec += 86400;
  if (cache_vec == R_NilValue) {
    format_hms(sec, buf);
    return Rf_mkCharLen(buf, 8);
  }
  SEXP ch = STRING_ELT(cache_vec, sec);
  if (ch == R_BlankString) {
    format_hms(sec, buf);
    ch = Rf_mkCharLen(buf, 8);
    SET_STRING_ELT(cache_vec, sec, ch);
  }
  return ch;
}

/* Helper to build R result data.frame without R-level data.frame() overhead */
static SEXP build_result_df(
    const NparResult *results,
    const char *const *file_names,
    size_t n,
    int has_flex) {

  int has_files = (file_names != NULL);
  int off = has_files ? 1 : 0;
  int ncols = off + (has_flex ? 9 : 7);
  SEXP df = PROTECT(Rf_allocVector(VECSXP, ncols));
  int n_prot = 1;

  SEXP c_file = R_NilValue;
  if (has_files) {
    c_file = PROTECT(Rf_allocVector(STRSXP, (R_xlen_t)n));
    n_prot++;
    for (size_t i = 0; i < n; ++i) {
      SET_STRING_ELT(c_file, (R_xlen_t)i, Rf_mkCharCE(file_names[i], CE_UTF8));
    }
  }

  SEXP c_IS = PROTECT(Rf_allocVector(REALSXP, (R_xlen_t)n));
  SEXP c_IV = PROTECT(Rf_allocVector(REALSXP, (R_xlen_t)n));
  SEXP c_RA = PROTECT(Rf_allocVector(REALSXP, (R_xlen_t)n));
  SEXP c_L5 = PROTECT(Rf_allocVector(REALSXP, (R_xlen_t)n));
  SEXP c_L5s = PROTECT(Rf_allocVector(STRSXP, (R_xlen_t)n));
  SEXP c_M10 = PROTECT(Rf_allocVector(REALSXP, (R_xlen_t)n));
  SEXP c_M10s = PROTECT(Rf_allocVector(STRSXP, (R_xlen_t)n));
  n_prot += 7;

  double *p_IS = REAL(c_IS);
  double *p_IV = REAL(c_IV);
  double *p_RA = REAL(c_RA);
  double *p_L5 = REAL(c_L5);
  double *p_M10 = REAL(c_M10);

  SEXP c_Lf = R_NilValue;
  SEXP c_Lfs = R_NilValue;
  double *p_Lf = NULL;

  if (has_flex) {
    c_Lf = PROTECT(Rf_allocVector(REALSXP, (R_xlen_t)n));
    c_Lfs = PROTECT(Rf_allocVector(STRSXP, (R_xlen_t)n));
    p_Lf = REAL(c_Lf);
    n_prot += 2;
  }

  SEXP cache_vec = R_NilValue;
  if (n >= 128) {
    cache_vec = PROTECT(Rf_allocVector(STRSXP, 86400));
    n_prot++;
  }

  for (size_t i = 0; i < n; ++i) {
    const NparResult *r = &results[i];
    p_IS[i] = r->IS;
    p_IV[i] = r->IV;
    p_RA[i] = r->RA;
    p_L5[i] = r->L5;
    p_M10[i] = r->M10;
    SET_STRING_ELT(c_L5s, (R_xlen_t)i, get_hms_charsxp(r->L5_sec, cache_vec));
    SET_STRING_ELT(c_M10s, (R_xlen_t)i, get_hms_charsxp(r->M10_sec, cache_vec));
    if (has_flex) {
      p_Lf[i] = r->Lflex;
      SET_STRING_ELT(c_Lfs, (R_xlen_t)i, get_hms_charsxp(r->Lflex_sec, cache_vec));
    }
  }

  if (has_files) SET_VECTOR_ELT(df, 0, c_file);
  SET_VECTOR_ELT(df, off + 0, c_IS);
  SET_VECTOR_ELT(df, off + 1, c_IV);
  SET_VECTOR_ELT(df, off + 2, c_RA);
  SET_VECTOR_ELT(df, off + 3, c_L5);
  SET_VECTOR_ELT(df, off + 4, c_L5s);
  SET_VECTOR_ELT(df, off + 5, c_M10);
  SET_VECTOR_ELT(df, off + 6, c_M10s);
  if (has_flex) {
    SET_VECTOR_ELT(df, off + 7, c_Lf);
    SET_VECTOR_ELT(df, off + 8, c_Lfs);
  }

  SEXP names = PROTECT(Rf_allocVector(STRSXP, ncols));
  n_prot++;
  if (has_files) SET_STRING_ELT(names, 0, Rf_mkChar("file"));
  SET_STRING_ELT(names, off + 0, Rf_mkChar("IS"));
  SET_STRING_ELT(names, off + 1, Rf_mkChar("IV"));
  SET_STRING_ELT(names, off + 2, Rf_mkChar("RA"));
  SET_STRING_ELT(names, off + 3, Rf_mkChar("L5"));
  SET_STRING_ELT(names, off + 4, Rf_mkChar("L5_starttime"));
  SET_STRING_ELT(names, off + 5, Rf_mkChar("M10"));
  SET_STRING_ELT(names, off + 6, Rf_mkChar("M10_starttime"));
  if (has_flex) {
    SET_STRING_ELT(names, off + 7, Rf_mkChar("Lflex"));
    SET_STRING_ELT(names, off + 8, Rf_mkChar("Lflex_starttime"));
  }
  Rf_setAttrib(df, R_NamesSymbol, names);

  /* Compact c(NA_integer_, -n) row.names attribute (zero O(n) rowname vector allocation!) */
  SEXP rownames = PROTECT(Rf_allocVector(INTSXP, 2));
  n_prot++;
  INTEGER(rownames)[0] = NA_INTEGER;
  INTEGER(rownames)[1] = -(int)n;
  Rf_setAttrib(df, R_RowNamesSymbol, rownames);

  SEXP cls = PROTECT(Rf_mkString("data.frame"));
  n_prot++;
  Rf_setAttrib(df, R_ClassSymbol, cls);

  UNPROTECT(n_prot);
  return df;
}

/*
 * .Call entry point: C_nparact_parse_t0(time_col_sexp)
 * Parses ONLY element 1 of a character or factor column into seconds-since-midnight.
 * Returns integer(1), or NA_INTEGER if unparseable.
 */
SEXP C_nparact_parse_t0(SEXP col_sexp) {
  if (XLENGTH(col_sexp) < 1) return Rf_ScalarInteger(NA_INTEGER);

  SEXP str_elt = R_NilValue;
  if (TYPEOF(col_sexp) == STRSXP) {
    str_elt = STRING_ELT(col_sexp, 0);
  } else if (Rf_isFactor(col_sexp)) {
    int idx = INTEGER(col_sexp)[0];
    if (idx == NA_INTEGER) return Rf_ScalarInteger(NA_INTEGER);
    SEXP lvls = Rf_getAttrib(col_sexp, R_LevelsSymbol);
    if (TYPEOF(lvls) != STRSXP || idx < 1 || idx > Rf_length(lvls)) {
      return Rf_ScalarInteger(NA_INTEGER);
    }
    str_elt = STRING_ELT(lvls, idx - 1);
  } else {
    return Rf_ScalarInteger(NA_INTEGER);
  }

  if (str_elt == NA_STRING) return Rf_ScalarInteger(NA_INTEGER);
  const char *s = CHAR(str_elt);
  int sec = 0;
  if (parse_hms_seconds(s, strlen(s), &sec) != 0) {
    return Rf_ScalarInteger(NA_INTEGER);
  }
  return Rf_ScalarInteger(sec);
}

/*
 * .Call entry point: C_nparact_single
 * Computes single-dataset measures (and optional plot vectors when want_plot == TRUE).
 */
SEXP C_nparact_single(
    SEXP act_sexp,
    SEXP sr_sexp,
    SEXP cutoff_sexp,
    SEXP fulldays_sexp,
    SEXP has_flex_sexp,
    SEXP minutes_sexp,
    SEXP t0_sec_sexp,
    SEXP want_plot_sexp,
    SEXP legacy_cran_sexp) {

  const double *act_dbl = NULL;
  const int *act_int = NULL;
  if (TYPEOF(act_sexp) == REALSXP) {
    act_dbl = REAL(act_sexp);
  } else if (TYPEOF(act_sexp) == INTSXP) {
    act_int = INTEGER(act_sexp);
  } else {
    Rf_error("Activity column must be numeric.");
  }

  size_t a_raw = (size_t)XLENGTH(act_sexp);
  double SR = Rf_asReal(sr_sexp);
  double cutoff = Rf_asReal(cutoff_sexp);
  int fulldays = Rf_asLogical(fulldays_sexp);
  int has_flex = Rf_asLogical(has_flex_sexp);
  int flex_minutes = Rf_asInteger(minutes_sexp);
  int t0_sec = Rf_asInteger(t0_sec_sexp);
  int want_plot = Rf_asLogical(want_plot_sexp);
  int legacy_cran = Rf_asLogical(legacy_cran_sexp);

  NparResult res;
  double minavg_out[1440];
  double *hrs_out = NULL;
  size_t n_hrs_out = 0;
  size_t a_cut = 0;

  int rc = nparact_compute_core(
      act_dbl, act_int, a_raw, SR, cutoff, fulldays,
      has_flex, flex_minutes, t0_sec, legacy_cran,
      NULL, want_plot ? minavg_out : NULL,
      NULL, NULL, NULL, NULL,
      want_plot ? &hrs_out : NULL,
      want_plot ? &n_hrs_out : NULL,
      &a_cut, &res);

  if (rc != NPAR_OK) {
    free(hrs_out);
    raise_npar_error(rc, NULL);
  }

  if (!want_plot) {
    return build_result_df(&res, NULL, 1, has_flex);
  }

  SEXP out_list = PROTECT(Rf_allocVector(VECSXP, 4));
  SET_VECTOR_ELT(out_list, 0, build_result_df(&res, NULL, 1, has_flex));

  SEXP r_hrs = PROTECT(Rf_allocMatrix(REALSXP, (int)n_hrs_out, 1));
  memcpy(REAL(r_hrs), hrs_out, n_hrs_out * sizeof(double));
  free(hrs_out);
  SET_VECTOR_ELT(out_list, 1, r_hrs);

  SEXP r_minavg = PROTECT(Rf_allocMatrix(REALSXP, 1440, 1));
  memcpy(REAL(r_minavg), minavg_out, 1440 * sizeof(double));
  SET_VECTOR_ELT(out_list, 2, r_minavg);

  SET_VECTOR_ELT(out_list, 3, Rf_ScalarReal((double)a_cut));

  UNPROTECT(3);
  return out_list;
}

static int cmp_cstr_ptr(const void *a, const void *b) {
  const char *sa = *(const char *const *)a;
  const char *sb = *(const char *const *)b;
  return strcmp(sa, sb);
}

static int arena_push_name(
    char **arena,
    size_t *arena_len,
    size_t *arena_cap,
    size_t **offsets,
    size_t *n,
    size_t *cap,
    const char *name,
    size_t nlen) {

  if (*arena_len + nlen > *arena_cap) {
    size_t ncap = (*arena_cap == 0) ? 65536 : (*arena_cap * 2);
    while (ncap < *arena_len + nlen) ncap *= 2;
    char *nb = (char *)realloc(*arena, ncap);
    if (!nb) return NPAR_ERR_OOM;
    *arena = nb;
    *arena_cap = ncap;
  }
  if (*n == *cap) {
    size_t ncap = (*cap == 0) ? 1024 : (*cap * 2);
    size_t *nb = (size_t *)realloc(*offsets, ncap * sizeof(size_t));
    if (!nb) return NPAR_ERR_OOM;
    *offsets = nb;
    *cap = ncap;
  }
  (*offsets)[(*n)++] = *arena_len;
  memcpy(*arena + *arena_len, name, nlen);
  *arena_len += nlen;
  return NPAR_OK;
}

/*
 * Scan `dir_path` in C (skipping dotfiles and subdirectories), packing all
 * filenames into a single contiguous `arena` allocation and returning a sorted
 * `names` pointer array (`n_files` entries). Caller frees `*out_names` and
 * `*out_arena`.
 */
static int scan_directory(
    const char *dir_path,
    size_t dir_len,
    char **out_arena,
    const char ***out_names,
    size_t *out_n) {

  *out_arena = NULL;
  *out_names = NULL;
  *out_n = 0;
  if (dir_len == 0) return NPAR_OK;

  char *dir_clean = (char *)malloc(dir_len + 1);
  if (!dir_clean) return NPAR_ERR_OOM;
  memcpy(dir_clean, dir_path, dir_len);
  dir_clean[dir_len] = '\0';

  char *arena = NULL;
  size_t arena_len = 0, arena_cap = 0;
  size_t *offsets = NULL;
  size_t n = 0, cap = 0;

#ifdef _WIN32
  int wdir_len = MultiByteToWideChar(CP_UTF8, 0, dir_clean, -1, NULL, 0);
  if (wdir_len <= 0) {
    free(dir_clean);
    return NPAR_OK;
  }
  wchar_t *wpat = (wchar_t *)malloc(((size_t)wdir_len + 3) * sizeof(wchar_t));
  if (!wpat) {
    free(dir_clean);
    return NPAR_ERR_OOM;
  }
  MultiByteToWideChar(CP_UTF8, 0, dir_clean, -1, wpat, wdir_len);
  size_t wlen = (size_t)(wdir_len - 1);
  if (wlen > 0 && wpat[wlen - 1] != L'\\' && wpat[wlen - 1] != L'/') {
    wpat[wlen++] = L'\\';
  }
  wpat[wlen++] = L'*';
  wpat[wlen] = L'\0';

  WIN32_FIND_DATAW ffd;
  HANDLE hFind = FindFirstFileW(wpat, &ffd);
  free(wpat);
  if (hFind == INVALID_HANDLE_VALUE) {
    free(dir_clean);
    return NPAR_OK;
  }

  do {
    if (ffd.cFileName[0] == L'.' || ffd.cFileName[0] == L'\0') continue;
    if (ffd.dwFileAttributes & FILE_ATTRIBUTE_DIRECTORY) continue;

    int u8_len = WideCharToMultiByte(CP_UTF8, 0, ffd.cFileName, -1, NULL, 0, NULL, NULL);
    if (u8_len <= 0) continue;
    char u8_stack[1024];
    char *u8_buf = ((size_t)u8_len <= sizeof(u8_stack)) ? u8_stack : (char *)malloc((size_t)u8_len);
    if (!u8_buf) {
      FindClose(hFind);
      free(offsets);
      free(arena);
      free(dir_clean);
      return NPAR_ERR_OOM;
    }
    WideCharToMultiByte(CP_UTF8, 0, ffd.cFileName, -1, u8_buf, u8_len, NULL, NULL);
    int rc = arena_push_name(&arena, &arena_len, &arena_cap, &offsets, &n, &cap, u8_buf, (size_t)u8_len);
    if (u8_buf != u8_stack) free(u8_buf);
    if (rc != NPAR_OK) {
      FindClose(hFind);
      free(offsets);
      free(arena);
      free(dir_clean);
      return rc;
    }
  } while (FindNextFileW(hFind, &ffd) != 0);
  FindClose(hFind);
#else
  DIR *dp = opendir(dir_clean);
  if (!dp) {
    free(dir_clean);
    return NPAR_OK;
  }

  int dfd = dirfd(dp);
  struct dirent *de;
  while ((de = readdir(dp)) != NULL) {
    const char *name = de->d_name;
    if (name[0] == '.' || name[0] == '\0') continue;

    size_t nlen = strlen(name);
    int skip = 0;
#ifdef DT_DIR
    if (de->d_type == DT_DIR) {
      skip = 1;
    } else if (de->d_type != DT_REG)
#endif
    {
      struct stat st;
      if (fstatat(dfd, name, &st, 0) != 0 || !S_ISREG(st.st_mode)) {
        skip = 1;
      }
    }
    if (skip) continue;

    if (arena_push_name(&arena, &arena_len, &arena_cap, &offsets, &n, &cap, name, nlen + 1) != NPAR_OK) {
      closedir(dp);
      free(offsets);
      free(arena);
      free(dir_clean);
      return NPAR_ERR_OOM;
    }
  }
  closedir(dp);
#endif

  free(dir_clean);
  if (n == 0) {
    free(offsets);
    free(arena);
    return NPAR_OK;
  }

  const char **names = (const char **)malloc(n * sizeof(const char *));
  if (!names) {
    free(offsets);
    free(arena);
    return NPAR_ERR_OOM;
  }
  for (size_t i = 0; i < n; ++i) {
    names[i] = arena + offsets[i];
  }
  free(offsets);

  qsort(names, n, sizeof(const char *), cmp_cstr_ptr);

  *out_arena = arena;
  *out_names = names;
  *out_n = n;
  return NPAR_OK;
}

/*
 * .Call entry point: C_nparact_loop
 * Multithreaded directory processor for nparACT_base_loop & nparACT_flex_loop.
 */
SEXP C_nparact_loop(
    SEXP dir_sexp,
    SEXP sr_sexp,
    SEXP cutoff_sexp,
    SEXP fulldays_sexp,
    SEXP has_flex_sexp,
    SEXP minutes_sexp,
    SEXP want_plot_sexp,
    SEXP legacy_cran_sexp,
    SEXP threads_sexp,
    SEXP filenames_sexp) {

  if (TYPEOF(dir_sexp) != STRSXP || XLENGTH(dir_sexp) != 1 || STRING_ELT(dir_sexp, 0) == NA_STRING) {
    Rf_error("'path' must be a single directory path string.");
  }

  const char *dir_path = Rf_translateCharUTF8(STRING_ELT(dir_sexp, 0));
  size_t dir_len = strlen(dir_path);
  while (dir_len > 1 && (dir_path[dir_len - 1] == '/' || dir_path[dir_len - 1] == '\\')) {
    dir_len--;
  }

  char *name_arena = NULL;
  const char **file_names = NULL;
  size_t n_files = 0;
  int scan_rc = scan_directory(dir_path, dir_len, &name_arena, &file_names, &n_files);
  if (scan_rc == NPAR_ERR_OOM) {
    Rf_error("Out of memory allocating file list.");
  }
  if (n_files == 0) {
    Rf_error("Oops, there are no files to be processed?");
  }

  int want_plot = Rf_asLogical(want_plot_sexp);
  int has_flex = Rf_asLogical(has_flex_sexp);
  int include_filenames = Rf_asLogical(filenames_sexp);
  int req_threads = Rf_asInteger(threads_sexp);
  int n_threads = detect_num_threads(req_threads, n_files);

  NparResult *results = (NparResult *)malloc(n_files * sizeof(NparResult));
  if (!results) {
    free(file_names);
    free(name_arena);
    Rf_error("Out of memory allocating result buffer.");
  }

  WorkerSlot *slots = (WorkerSlot *)calloc((size_t)n_threads, sizeof(WorkerSlot));
  if (!slots) {
    free(results);
    free(file_names);
    free(name_arena);
    Rf_error("Out of memory allocating worker slots.");
  }

  int dir_fd = -1;
#ifndef _WIN32
  {
    char *dir_clean = (char *)malloc(dir_len + 1);
    if (dir_clean) {
      memcpy(dir_clean, dir_path, dir_len);
      dir_clean[dir_len] = '\0';
#ifdef O_DIRECTORY
      dir_fd = open(dir_clean, O_RDONLY | O_DIRECTORY);
#else
      dir_fd = open(dir_clean, O_RDONLY);
#endif
      free(dir_clean);
    }
  }
#endif

  BatchJob job;
  job.dir_path = dir_path;
  job.dir_len = dir_len;
  job.dir_fd = dir_fd;
  job.file_names = file_names;
  job.n_files = n_files;
  job.SR = Rf_asReal(sr_sexp);
  job.cutoff = Rf_asReal(cutoff_sexp);
  job.fulldays = Rf_asLogical(fulldays_sexp);
  job.has_flex = has_flex;
  job.flex_minutes = Rf_asInteger(minutes_sexp);
  job.legacy_cran = Rf_asLogical(legacy_cran_sexp);
  job.want_plot = want_plot;
  job.results = results;
  job.next_idx = 0;
  job.abort_code = 0;
  job.abort_file_idx = 0;

  for (int t = 0; t < n_threads; ++t) {
    slots[t].job = &job;
  }

  if (n_threads <= 1) {
    run_worker_loop(&slots[0]);
  } else {
#ifdef _WIN32
    HANDLE *handles = (HANDLE *)malloc((size_t)(n_threads - 1) * sizeof(HANDLE));
    int spawned = 0;
    if (handles) {
      for (int t = 0; t < n_threads - 1; ++t) {
        uintptr_t h = _beginthreadex(NULL, 0, win_worker_entry, &slots[t + 1], 0, NULL);
        if (h != 0) handles[spawned++] = (HANDLE)h;
      }
    }
    run_worker_loop(&slots[0]);
    for (int t = 0; t < spawned; ++t) {
      WaitForSingleObject(handles[t], INFINITE);
      CloseHandle(handles[t]);
    }
    free(handles);
#else
    pthread_t *tids = (pthread_t *)malloc((size_t)(n_threads - 1) * sizeof(pthread_t));
    int spawned = 0;
    if (tids) {
      for (int t = 0; t < n_threads - 1; ++t) {
        if (pthread_create(&tids[spawned], NULL, posix_worker_entry, &slots[t + 1]) == 0) {
          spawned++;
        }
      }
    }
    run_worker_loop(&slots[0]);
    for (int t = 0; t < spawned; ++t) {
      pthread_join(tids[t], NULL);
    }
    free(tids);
#endif
  }

#ifndef _WIN32
  if (dir_fd >= 0) close(dir_fd);
#endif

  int err = (int)job.abort_code;
  size_t err_idx = (size_t)job.abort_file_idx;
  const char *err_file = (err != 0 && err_idx < n_files) ? file_names[err_idx] : NULL;

  if (err != NPAR_OK) {
    char err_file_buf[1024];
    if (err_file) {
      strncpy(err_file_buf, err_file, sizeof(err_file_buf) - 1);
      err_file_buf[sizeof(err_file_buf) - 1] = '\0';
    }
    free(slots);
    free(results);
    free(file_names);
    free(name_arena);
    raise_npar_error(err, err_file ? err_file_buf : NULL);
  }

  const char *const *names_for_df = include_filenames ? file_names : NULL;

  if (!want_plot) {
    SEXP df = build_result_df(results, names_for_df, n_files, has_flex);
    free(slots);
    free(results);
    free(file_names);
    free(name_arena);
    return df;
  }

  /* Reduce per-worker 24-hour grand-average accumulators (zero O(n_files) plot buffer!) */
  double ga_sum[24] = {0.0};
  size_t ga_cnt[24] = {0};
  for (int t = 0; t < n_threads; ++t) {
    for (int h = 0; h < 24; ++h) {
      ga_sum[h] += slots[t].ga_sum[h];
      ga_cnt[h] += slots[t].ga_cnt[h];
    }
  }
  free(slots);

  SEXP out_list = PROTECT(Rf_allocVector(VECSXP, 2));
  SET_VECTOR_ELT(out_list, 0, build_result_df(results, names_for_df, n_files, has_flex));
  free(results);
  free(file_names);
  free(name_arena);

  SEXP r_ga = PROTECT(Rf_allocMatrix(REALSXP, 1, 24));
  double *p_ga = REAL(r_ga);
  for (int h = 0; h < 24; ++h) {
    p_ga[h] = (ga_cnt[h] > 0) ? (ga_sum[h] / (double)ga_cnt[h]) : NA_REAL;
  }
  SET_VECTOR_ELT(out_list, 1, r_ga);

  UNPROTECT(2);
  return out_list;
}

static const R_CallMethodDef CallEntries[] = {
  {"C_nparact_parse_t0", (DL_FUNC)&C_nparact_parse_t0, 1},
  {"C_nparact_single",   (DL_FUNC)&C_nparact_single,   9},
  {"C_nparact_loop",     (DL_FUNC)&C_nparact_loop,     10},
  {NULL, NULL, 0}
};

void R_init_nparACT(DllInfo *dll) {
  R_registerRoutines(dll, NULL, CallEntries, NULL, NULL);
  R_useDynamicSymbols(dll, FALSE);
  R_forceSymbols(dll, TRUE);
}
