/*
 * .Call wrappers around libhegel's C API.
 *
 * R drives the loop: it asks for a test case, draws values, runs the property
 * and reports the outcome. No R code ever runs inside a libhegel call, so R
 * errors never longjmp across Rust frames. Rf_error() below is only reached
 * after libhegel has returned.
 *
 * Runs and test cases are external pointers with finalizers, so an interrupt
 * or an error can't leak them.
 */
#include <float.h>
#include <math.h>
#include <stdbool.h>
#include <stdlib.h>
#include <string.h>

#include <R.h>
#include <Rinternals.h>
#include <R_ext/Rdynload.h>

#include "hegel.h"

/* How often NA appears when a generator allows it. */
#define NA_PROBABILITY 0.1

static hegel_context_t *ctx = NULL;
static uint64_t label_element = 0;

static void check(hegel_result_t rc) {
  if (rc == HEGEL_OK) return;
  hegel_string_t err = hegel_context_last_error(ctx);
  Rf_error("libhegel error %d: %.*s", (int)rc, (int)err.len, err.data ? err.data : "");
}

/*
 * What the engine prints. It calls back from inside its own calls, where R's API
 * could longjmp across Rust frames, so lines are only stored here. R collects
 * them with C_take_output() once the call has returned.
 */
static char *output = NULL;
static size_t output_len = 0, output_cap = 0;

static void store_output(void *user_data, const char *line, size_t len) {
  (void)user_data;
  if (output_len + len + 1 > output_cap) {
    size_t cap = (output_len + len + 1) * 2;
    char *grown = realloc(output, cap);
    if (grown == NULL) return;
    output = grown;
    output_cap = cap;
  }
  memcpy(output + output_len, line, len);
  output_len += len;
  output[output_len++] = '\n';
}

SEXP C_take_output(void) {
  if (output_len == 0) return R_NilValue;
  SEXP out = PROTECT(Rf_allocVector(STRSXP, 1));
  SET_STRING_ELT(out, 0, Rf_mkCharLenCE(output, (int)output_len, CE_UTF8));
  output_len = 0;
  UNPROTECT(1);
  return out;
}

/*
 * A draw can end the test case instead of giving a value: the engine is out of
 * choices, or it rejected the case. R turns these into conditions.
 */
#define ENDED(rc) ((rc) == HEGEL_E_STOP_TEST || (rc) == HEGEL_E_ASSUME)
static SEXP ended(hegel_result_t rc) {
  return rc == HEGEL_E_ASSUME ? Rf_install("rejected") : R_NilValue;
}

static hegel_string_t as_hegel_string(SEXP x) {
  if (TYPEOF(x) != STRSXP || XLENGTH(x) < 1) Rf_error("Expected a string.");
  const char *s = Rf_translateCharUTF8(STRING_ELT(x, 0));
  hegel_string_t out;
  out.data = s;
  out.len = strlen(s);
  return out;
}

static SEXP from_hegel_string(hegel_string_t s) {
  return Rf_ScalarString(Rf_mkCharLenCE(s.data, (int)s.len, CE_UTF8));
}

static void *get_ptr(SEXP x, const char *what) {
  void *p = TYPEOF(x) == EXTPTRSXP ? R_ExternalPtrAddr(x) : NULL;
  if (p == NULL) Rf_error("This %s is no longer active.", what);
  return p;
}

static void run_finalizer(SEXP x) {
  hegel_run_t *run = R_ExternalPtrAddr(x);
  if (run != NULL) { hegel_run_free(ctx, run); R_ClearExternalPtr(x); }
}

static void case_finalizer(SEXP x) {
  hegel_test_case_t *tc = R_ExternalPtrAddr(x);
  if (tc != NULL) { hegel_test_case_free(ctx, tc); R_ClearExternalPtr(x); }
}

static void strgen_finalizer(SEXP x) {
  hegel_string_generator_t *g = R_ExternalPtrAddr(x);
  if (g != NULL) { hegel_string_generator_free(ctx, g); R_ClearExternalPtr(x); }
}

/* ---- Settings ---------------------------------------------------------- */

static void settings_finalizer(SEXP x) {
  hegel_settings_t *s = R_ExternalPtrAddr(x);
  if (s != NULL) { hegel_settings_free(ctx, s); R_ClearExternalPtr(x); }
}

static SEXP new_ptr(R_CFinalizer_t finalizer, SEXP keep_alive) {
  SEXP out = PROTECT(R_MakeExternalPtr(NULL, R_NilValue, keep_alive));
  R_RegisterCFinalizerEx(out, finalizer, TRUE);
  UNPROTECT(1);
  return out;
}

/* The engine resolves profiles, hegel.toml and HEGEL_* variables here. */
SEXP C_settings_new(SEXP profile) {
  SEXP out = PROTECT(new_ptr(settings_finalizer, R_NilValue));
  hegel_settings_t *s = NULL;
  check(Rf_isNull(profile)
    ? hegel_settings_new(ctx, &s)
    : hegel_settings_new_for_profile(ctx, as_hegel_string(profile), &s));
  R_SetExternalPtrAddr(out, s);
  UNPROTECT(1);
  return out;
}

/* Names and values are the ones hegel.toml uses; the engine parses them. */
SEXP C_settings_set(SEXP settings, SEXP key, SEXP value) {
  check(hegel_settings_set_from_string(ctx, get_ptr(settings, "settings object"),
                                       as_hegel_string(key), as_hegel_string(value)));
  return R_NilValue;
}

/* Where the test is, for the engine's run logs. `file` groups the tests in it. */
SEXP C_settings_set_location(SEXP settings, SEXP file, SEXP line, SEXP name) {
  hegel_string_t path = as_hegel_string(file);
  hegel_string_t group = path;
  for (size_t i = 0; i < path.len; i++) {
    if (path.data[i] == '/' || path.data[i] == '\\') {
      group.data = path.data + i + 1;
      group.len = path.len - i - 1;
    }
  }
  check(hegel_settings_set_test_location(ctx, get_ptr(settings, "settings object"), path,
                                         (uint32_t)Rf_asInteger(line), group,
                                         as_hegel_string(name)));
  return R_NilValue;
}

SEXP C_settings_get(SEXP settings) {
  hegel_settings_t *s = get_ptr(settings, "settings object");
  uint64_t test_cases = 0;
  uint32_t phases = 0;
  bool derandomize = false, print_blob = false, multiple = false;
  check(hegel_settings_get_test_cases(ctx, s, &test_cases));
  check(hegel_settings_get_phases(ctx, s, &phases));
  check(hegel_settings_get_derandomize(ctx, s, &derandomize));
  check(hegel_settings_get_print_blob(ctx, s, &print_blob));
  check(hegel_settings_get_report_multiple_failures(ctx, s, &multiple));
  const char *names[] = {"test_cases", "explicit_phase", "derandomize", "print_blob",
                         "report_multiple_failures", ""};
  SEXP out = PROTECT(Rf_mkNamed(VECSXP, names));
  SET_VECTOR_ELT(out, 0, Rf_ScalarReal((double)test_cases));
  SET_VECTOR_ELT(out, 1, Rf_ScalarLogical((phases & HEGEL_PHASE_EXPLICIT) != 0));
  SET_VECTOR_ELT(out, 2, Rf_ScalarLogical(derandomize));
  SET_VECTOR_ELT(out, 3, Rf_ScalarLogical(print_blob));
  SET_VECTOR_ELT(out, 4, Rf_ScalarLogical(multiple));
  UNPROTECT(1);
  return out;
}

SEXP C_register_profile(SEXP name, SEXP settings) {
  check(hegel_settings_register_profile(ctx, as_hegel_string(name),
                                        get_ptr(settings, "settings object")));
  return R_NilValue;
}

SEXP C_set_default_profile(SEXP name) {
  check(hegel_set_default_profile(ctx, as_hegel_string(name)));
  return R_NilValue;
}

/* ---- Runs -------------------------------------------------------------- */

/* blob: NULL to explore, or a string to replay. */
SEXP C_run_start(SEXP settings, SEXP blob) {
  /* Allocated first, so an allocation failure can't strand a run. */
  SEXP out = PROTECT(new_ptr(run_finalizer, R_NilValue));
  hegel_settings_t *s = get_ptr(settings, "settings object");
  hegel_run_t *run = NULL;
  output_len = 0;
  check(Rf_isNull(blob)
    ? hegel_run_start(ctx, s, store_output, NULL, &run)
    : hegel_run_start_blob(ctx, s, as_hegel_string(blob), store_output, NULL, &run));
  R_SetExternalPtrAddr(out, run);
  UNPROTECT(1);
  return out;
}

SEXP C_run_free(SEXP run) { run_finalizer(run); return R_NilValue; }

/* Start the next test case. Sets `handle` and `wants_output` in the environment
 * `tc`, and returns FALSE when there are no more. */
SEXP C_next_case(SEXP run, SEXP tc) {
  hegel_run_t *r = get_ptr(run, "run");
  SEXP out = PROTECT(new_ptr(case_finalizer, run)); /* keeps run alive */
  hegel_test_case_t *t = NULL;
  check(hegel_next_test_case(ctx, r, &t));
  bool wants = false;
  if (t != NULL) {
    R_SetExternalPtrAddr(out, t);
    check(hegel_test_case_wants_output(ctx, t, &wants));
  }
  Rf_defineVar(Rf_install("handle"), t != NULL ? out : R_NilValue, tc);
  Rf_defineVar(Rf_install("wants_output"), Rf_ScalarLogical(wants), tc);
  UNPROTECT(1);
  return Rf_ScalarLogical(t != NULL);
}

/* failure: NULL, or c(origin, summary, detail). origin groups failures that are
 * the same bug. Returns what the engine has printed, or NULL. */
SEXP C_case_done(SEXP tc, SEXP status, SEXP failure) {
  hegel_test_case_t *t = get_ptr(tc, "test case");
  uint32_t st = (uint32_t)Rf_asInteger(status);
  if (Rf_isNull(failure)) {
    check(hegel_mark_complete(ctx, t, st, NULL, NULL, NULL));
  } else {
    if (TYPEOF(failure) != STRSXP || XLENGTH(failure) != 3) {
      Rf_error("A failure needs an origin, a summary and details.");
    }
    hegel_string_t part[3];
    for (int i = 0; i < 3; i++) {
      part[i].data = Rf_translateCharUTF8(STRING_ELT(failure, i));
      part[i].len = strlen(part[i].data);
    }
    check(hegel_mark_complete(ctx, t, st, &part[0], &part[1], &part[2]));
  }
  case_finalizer(tc);
  return C_take_output();
}

static void set_optional(SEXP out, size_t i, const hegel_string_t *s) {
  SET_STRING_ELT(out, (R_xlen_t)i,
                 s ? Rf_mkCharLenCE(s->data, (int)s->len, CE_UTF8) : NA_STRING);
}

SEXP C_run_result(SEXP run) {
  hegel_run_result_t *res = NULL;
  check(hegel_run_result(ctx, get_ptr(run, "run"), &res));
  hegel_run_status_t status;
  hegel_run_error_kind_t kind = HEGEL_RUN_ERROR_NONE;
  uint32_t health_check = 0;
  size_t n = 0;
  const hegel_string_t *err = NULL;
  hegel_run_result_status(ctx, res, &status);
  hegel_run_result_failure_count(ctx, res, &n);
  if (status == HEGEL_RUN_STATUS_ERROR) {
    hegel_run_result_error(ctx, res, &err);
    hegel_run_result_error_kind(ctx, res, &kind, &health_check);
  }

  const char *names[] = {"status", "error", "error_kind", "origin", "output",
                         "caveat", "blob", ""};
  SEXP out = PROTECT(Rf_mkNamed(VECSXP, names));
  SET_VECTOR_ELT(out, 0, Rf_mkString(status == HEGEL_RUN_STATUS_PASSED ? "passed"
                                     : status == HEGEL_RUN_STATUS_FAILED ? "failed"
                                                                         : "error"));
  SET_VECTOR_ELT(out, 1, err ? from_hegel_string(*err) : Rf_mkString(""));
  SET_VECTOR_ELT(out, 2, Rf_ScalarInteger((int)kind));
  for (int j = 3; j < 7; j++) SET_VECTOR_ELT(out, j, Rf_allocVector(STRSXP, (R_xlen_t)n));
  for (size_t i = 0; i < n; i++) {
    hegel_failure_t *f = NULL;
    if (hegel_run_result_failure(ctx, res, i, &f) != HEGEL_OK) continue;
    hegel_string_t origin = {"", 0};
    const hegel_string_t *text = NULL, *caveat = NULL, *blob = NULL;
    hegel_failure_origin(ctx, f, &origin);
    hegel_failure_output(ctx, f, &text);
    hegel_failure_caveat(ctx, f, &caveat);
    hegel_failure_reproduction_blob(ctx, f, &blob);
    set_optional(VECTOR_ELT(out, 3), i, &origin);
    set_optional(VECTOR_ELT(out, 4), i, text);
    set_optional(VECTOR_ELT(out, 5), i, caveat);
    set_optional(VECTOR_ELT(out, 6), i, blob);
    hegel_failure_free(ctx, f);
  }
  hegel_run_result_free(ctx, res);
  UNPROTECT(1);
  return out;
}

/* ---- Reporting from a test case ---------------------------------------- */

SEXP C_note(SEXP tc, SEXP text) {
  check(hegel_note(ctx, get_ptr(tc, "test case"), as_hegel_string(text)));
  return R_NilValue;
}

SEXP C_target(SEXP tc, SEXP score, SEXP label) {
  check(hegel_target(ctx, get_ptr(tc, "test case"), Rf_asReal(score), as_hegel_string(label)));
  return R_NilValue;
}

/* value: NULL to count the event, or a number to summarise. */
SEXP C_event(SEXP tc, SEXP label, SEXP value) {
  hegel_test_case_t *t = get_ptr(tc, "test case");
  check(Rf_isNull(value) ? hegel_event(ctx, t, as_hegel_string(label))
                         : hegel_event_value(ctx, t, Rf_asReal(value), as_hegel_string(label)));
  return R_NilValue;
}

/* ---- Drawing vectors --------------------------------------------------- */

typedef enum {
  DRAW_INTEGER, DRAW_DOUBLE, DRAW_LOGICAL, DRAW_CHARACTER, DRAW_DATE, DRAW_TIMESTAMP,
  DRAW_TIME, DRAW_DURATION
} draw_kind_t;

typedef struct {
  draw_kind_t kind;
  double min, max;
  bool na, nan, inf, exclude_min, exclude_max;
  double smallest; /* smallest nonzero magnitude */
  double p;        /* probability of TRUE */
  const hegel_string_generator_t *strings;
  const hegel_string_generator_t *latin1; /* for strings in Latin-1, or NULL */
  const hegel_date_options_t *dates; /* allowed weekdays and months, or NULL */
  uint32_t precision;                /* for timestamps, times and durations */
  double unit;                       /* for durations, in seconds */
} element_t;

/* In place. Every character must be below U+0100, so at most two bytes. */
static size_t latin1_from_utf8(char *s, size_t len) {
  size_t n = 0;
  for (size_t i = 0; i < len; i++) {
    unsigned char c = (unsigned char)s[i];
    if (c >= 0xC0 && i + 1 < len) c = (unsigned char)((c << 6) | ((unsigned char)s[++i] & 0x3F));
    s[n++] = (char)c;
  }
  return n;
}

/* R counts dates in days from 1970-01-01, and the engine uses year, month and
 * day. The conversions are Howard Hinnant's, for the proleptic Gregorian
 * calendar. */
static hegel_date_t date_from_days(double days) {
  int64_t z = (int64_t)days + 719468;
  int64_t era = (z >= 0 ? z : z - 146096) / 146097;
  int64_t doe = z - era * 146097;
  int64_t yoe = (doe - doe / 1460 + doe / 36524 - doe / 146096) / 365;
  int64_t doy = doe - (365 * yoe + yoe / 4 - yoe / 100);
  int64_t mp = (5 * doy + 2) / 153;
  hegel_date_t out;
  out.day = (uint8_t)(doy - (153 * mp + 2) / 5 + 1);
  out.month = (uint8_t)(mp < 10 ? mp + 3 : mp - 9);
  out.year = (int32_t)(yoe + era * 400 + (out.month <= 2));
  return out;
}

static double days_from_date(hegel_date_t d) {
  int64_t y = (int64_t)d.year - (d.month <= 2);
  int64_t era = (y >= 0 ? y : y - 399) / 400;
  int64_t yoe = y - era * 400;
  int64_t doy = (153 * (d.month + (d.month > 2 ? -3 : 9)) + 2) / 5 + d.day - 1;
  int64_t doe = yoe * 365 + yoe / 4 - yoe / 100 + doy;
  return (double)(era * 146097 + doe - 719468);
}

static hegel_timestamp_t timestamp_from_seconds(double x) {
  hegel_timestamp_t out;
  double whole = floor(x);
  double nano = floor((x - whole) * 1e9);
  out.second = (int64_t)whole;
  out.nanosecond = nano > 999999999 ? 999999999 : (uint32_t)nano;
  return out;
}

/* These are small enough that rounding to a nanosecond gives the number that was
 * meant, such as 0.3 seconds. */
static hegel_duration_t duration_from_seconds(double x) {
  hegel_duration_t out;
  double whole = trunc(x);
  double nano = round((x - whole) * 1e9);
  if (fabs(nano) >= 1e9) { whole += nano / 1e9; nano = 0; }
  out.seconds = (int64_t)whole;
  out.nanoseconds = (int32_t)nano;
  return out;
}

/* x: seconds since midnight. */
static hegel_time_t time_from_seconds(double x) {
  hegel_duration_t d = duration_from_seconds(x);
  hegel_time_t out;
  out.hour = (uint8_t)(d.seconds / 3600);
  out.minute = (uint8_t)(d.seconds / 60 % 60);
  out.second = (uint8_t)(d.seconds % 60);
  out.nanosecond = (uint32_t)d.nanoseconds;
  return out;
}

/* masks: c(weekdays, months), where 0 means no limit. Free the result. */
static hegel_result_t date_options(const double *masks, hegel_date_options_t **out) {
  *out = NULL;
  if (masks[0] == 0 && masks[1] == 0) return HEGEL_OK;
  hegel_result_t rc = hegel_date_options_new(ctx, out);
  if (rc == HEGEL_OK && masks[0] != 0) {
    rc = hegel_date_options_set_weekdays(ctx, *out, (uint32_t)masks[0]);
  }
  if (rc == HEGEL_OK && masks[1] != 0) {
    rc = hegel_date_options_set_months(ctx, *out, (uint32_t)masks[1]);
  }
  return rc;
}

/* Report bad limits when a generator is made, not when a test runs. */
SEXP C_validate_dates(SEXP min, SEXP max, SEXP masks) {
  hegel_date_options_t *options = NULL;
  hegel_result_t rc = date_options(REAL(masks), &options);
  if (rc == HEGEL_OK) {
    rc = hegel_validate_date(ctx, date_from_days(Rf_asReal(min)), date_from_days(Rf_asReal(max)),
                             options);
  }
  char msg[512] = "";
  if (rc != HEGEL_OK) {
    hegel_string_t err = hegel_context_last_error(ctx);
    snprintf(msg, sizeof msg, "%.*s", (int)err.len, err.data ? err.data : "");
  }
  if (options != NULL) hegel_date_options_free(ctx, options);
  if (rc != HEGEL_OK) Rf_error("libhegel error %d: %s", (int)rc, msg);
  return R_NilValue;
}

SEXP C_validate_timestamps(SEXP min, SEXP max, SEXP precision) {
  check(hegel_validate_timestamp(ctx, timestamp_from_seconds(Rf_asReal(min)),
                                 timestamp_from_seconds(Rf_asReal(max)),
                                 (uint32_t)Rf_asReal(precision)));
  return R_NilValue;
}

SEXP C_validate_times(SEXP min, SEXP max, SEXP precision) {
  check(hegel_validate_time(ctx, time_from_seconds(Rf_asReal(min)),
                            time_from_seconds(Rf_asReal(max)), (uint32_t)Rf_asReal(precision)));
  return R_NilValue;
}

SEXP C_validate_durations(SEXP min, SEXP max, SEXP precision) {
  check(hegel_validate_duration(ctx, duration_from_seconds(Rf_asReal(min)),
                                duration_from_seconds(Rf_asReal(max)),
                                (uint32_t)Rf_asReal(precision)));
  return R_NilValue;
}

/*
 * Draw one element into out[i]. The value is drawn before deciding whether it is
 * NA: if NA came first it would need fewer choices, so failures would shrink to
 * NA even when an ordinary value fails too.
 */
static hegel_result_t draw_element(hegel_test_case_t *tc, const element_t *e,
                                   SEXP out, R_xlen_t i) {
  hegel_result_t rc = HEGEL_E_INTERNAL;
  switch (e->kind) {
  case DRAW_INTEGER: {
    int64_t v = 0;
    rc = hegel_generate_integer(ctx, tc, (int64_t)e->min, (int64_t)e->max, &v);
    INTEGER(out)[i] = (int)v;
    break;
  }
  case DRAW_DOUBLE: {
    double v = 0;
    rc = hegel_generate_float(ctx, tc, 64, e->min, e->max, e->nan, e->inf,
                              e->exclude_min, e->exclude_max, e->smallest, &v);
    /* Normalise NaN payloads: one could otherwise read as NA in R. */
    REAL(out)[i] = isnan(v) ? R_NaN : v;
    break;
  }
  case DRAW_LOGICAL: {
    bool v = false;
    rc = hegel_generate_boolean(ctx, tc, e->p, false, false, &v);
    LOGICAL(out)[i] = v;
    break;
  }
  case DRAW_DATE: {
    hegel_date_t v = {1970, 1, 1};
    rc = hegel_generate_date(ctx, tc, date_from_days(e->min), date_from_days(e->max), e->dates, &v);
    REAL(out)[i] = days_from_date(v);
    break;
  }
  case DRAW_TIMESTAMP: {
    hegel_timestamp_t v = {0, 0};
    rc = hegel_generate_timestamp(ctx, tc, timestamp_from_seconds(e->min),
                                  timestamp_from_seconds(e->max), e->precision, &v);
    REAL(out)[i] = (double)v.second + v.nanosecond / 1e9;
    break;
  }
  case DRAW_TIME: {
    hegel_time_t v = {0, 0, 0, 0};
    rc = hegel_generate_time(ctx, tc, time_from_seconds(e->min), time_from_seconds(e->max),
                             e->precision, &v);
    REAL(out)[i] = v.hour * 3600.0 + v.minute * 60.0 + v.second + v.nanosecond / 1e9;
    break;
  }
  case DRAW_DURATION: {
    hegel_duration_t v = {0, 0};
    rc = hegel_generate_duration(ctx, tc, duration_from_seconds(e->min),
                                 duration_from_seconds(e->max), e->precision, &v);
    REAL(out)[i] = ((double)v.seconds + v.nanoseconds / 1e9) / e->unit;
    break;
  }
  case DRAW_CHARACTER: {
    /* UTF-8 is the simpler choice, so failures only shrink to Latin-1 if it
     * matters. */
    bool latin1 = e->strings == NULL;
    if (e->strings != NULL && e->latin1 != NULL) {
      rc = hegel_generate_boolean(ctx, tc, 0.5, false, false, &latin1);
      if (rc != HEGEL_OK) return rc;
    }
    hegel_owned_string_t s;
    rc = hegel_generate_string(ctx, tc, latin1 ? e->latin1 : e->strings, &s);
    if (rc != HEGEL_OK) return rc;
    /* Copy to R-managed memory first, so mkChar failing can't leak `s`. */
    size_t len = s.len;
    const void *vmax = vmaxget();
    char *buf = R_alloc(len + 1, 1);
    memcpy(buf, s.data, len);
    hegel_owned_string_free(ctx, &s);
    if (latin1) len = latin1_from_utf8(buf, len);
    SET_STRING_ELT(out, i, Rf_mkCharLenCE(buf, (int)len, latin1 ? CE_LATIN1 : CE_UTF8));
    vmaxset(vmax);
    break;
  }
  }
  if (rc != HEGEL_OK || !e->na) return rc;

  bool is_na = false;
  rc = hegel_generate_boolean(ctx, tc, NA_PROBABILITY, false, false, &is_na);
  if (rc != HEGEL_OK || !is_na) return rc;
  switch (e->kind) {
  case DRAW_INTEGER:   INTEGER(out)[i] = NA_INTEGER; break;
  case DRAW_DOUBLE:
  case DRAW_DATE:
  case DRAW_TIMESTAMP:
  case DRAW_TIME:
  case DRAW_DURATION:  REAL(out)[i] = NA_REAL; break;
  case DRAW_LOGICAL:   LOGICAL(out)[i] = NA_LOGICAL; break;
  case DRAW_CHARACTER: SET_STRING_ELT(out, i, NA_STRING); break;
  }
  return HEGEL_OK;
}

/* Span labels are 64-bit hashes, which R can't hold as numbers. Kept as raw. */
static uint64_t as_label(SEXP x) {
  uint64_t label;
  if (TYPEOF(x) != RAWSXP || XLENGTH(x) != sizeof label) Rf_error("Invalid span label.");
  memcpy(&label, RAW(x), sizeof label);
  return label;
}

static const SEXPTYPE kind_types[] = {INTSXP, REALSXP, LGLSXP, STRSXP,
                                      REALSXP, REALSXP, REALSXP, REALSXP};

/* Read what to draw. Any date options are the caller's to free. */
static hegel_result_t read_element(element_t *e, hegel_date_options_t **options, SEXP kind,
                                   SEXP min, SEXP max, SEXP flags, SEXP p, SEXP strings) {
  e->kind = (draw_kind_t)Rf_asInteger(kind);
  e->min = Rf_asReal(min);
  e->max = Rf_asReal(max);
  e->na = LOGICAL(flags)[0];
  e->nan = LOGICAL(flags)[1];
  e->inf = LOGICAL(flags)[2];
  e->exclude_min = LOGICAL(flags)[3];
  e->exclude_max = LOGICAL(flags)[4];
  e->smallest = LOGICAL(flags)[5] ? 5e-324 : DBL_MIN;
  /* `p` holds whatever else the kind needs: a probability, the weekday and month
   * masks, or a precision, followed by the unit for a duration. */
  e->p = REAL(p)[0];
  e->precision = e->kind >= DRAW_TIMESTAMP ? (uint32_t)REAL(p)[0] : 0;
  e->unit = e->kind == DRAW_DURATION ? REAL(p)[1] : 1;
  /* strings: list(UTF-8, Latin-1), either of which can be NULL. */
  e->strings = e->latin1 = NULL;
  if (e->kind == DRAW_CHARACTER) {
    SEXP utf8 = VECTOR_ELT(strings, 0), latin1 = VECTOR_ELT(strings, 1);
    if (!Rf_isNull(utf8)) e->strings = get_ptr(utf8, "string generator");
    if (!Rf_isNull(latin1)) e->latin1 = get_ptr(latin1, "string generator");
    if (e->strings == NULL && e->latin1 == NULL) Rf_error("No string generator.");
  }
  *options = NULL;
  hegel_result_t rc = e->kind == DRAW_DATE ? date_options(REAL(p), options) : HEGEL_OK;
  e->dates = *options;
  return rc;
}

/* label: put the whole draw in a span of its own, or NULL if R has done so. */
SEXP C_draw_vector(SEXP tc_, SEXP kind, SEXP min, SEXP max, SEXP size,
                   SEXP flags, SEXP p, SEXP strings, SEXP label) {
  hegel_test_case_t *tc = get_ptr(tc_, "test case");
  element_t e;
  hegel_date_options_t *options;
  hegel_result_t rc = read_element(&e, &options, kind, min, max, flags, p, strings);
  if (rc == HEGEL_OK && !Rf_isNull(label)) rc = hegel_start_span(ctx, tc, as_label(label));
  R_xlen_t lo = (R_xlen_t)REAL(size)[0];
  /* Inf means no upper bound. */
  R_xlen_t hi = R_FINITE(REAL(size)[1]) ? (R_xlen_t)REAL(size)[1] : R_XLEN_T_MAX;

  PROTECT_INDEX ipx;
  R_xlen_t cap = lo > 8 ? lo : (hi < 8 ? hi : 8), n = 0;
  SEXP out;
  PROTECT_WITH_INDEX(out = Rf_allocVector(kind_types[e.kind], cap), &ipx);

  if (rc != HEGEL_OK) {
    /* Reported below. */
  } else if (lo == hi) {
    /* Fixed length: no size for the engine to choose or shrink. */
    for (; n < lo && rc == HEGEL_OK; n++) rc = draw_element(tc, &e, out, n);
  } else {
    hegel_collection_t *coll = NULL;
    rc = hegel_new_collection(ctx, tc, (uint64_t)lo,
                              hi == R_XLEN_T_MAX ? UINT64_MAX : (uint64_t)hi, &coll);
    while (rc == HEGEL_OK) {
      bool more = false;
      rc = hegel_collection_more(ctx, tc, coll, &more);
      if (rc != HEGEL_OK || !more) break;
      if (n == cap) {
        cap = cap > hi / 2 ? hi : cap * 2;
        REPROTECT(out = Rf_xlengthgets(out, cap), ipx);
      }
      rc = hegel_start_span(ctx, tc, label_element);
      if (rc == HEGEL_OK) rc = draw_element(tc, &e, out, n);
      if (rc == HEGEL_OK) rc = hegel_stop_span(ctx, tc, false);
      if (rc == HEGEL_OK) n++;
    }
    if (coll != NULL) {
      /* Freeing would clear the error message, so only free on success/stop. */
      if (rc == HEGEL_OK || ENDED(rc)) hegel_collection_free(ctx, coll);
    }
  }
  if (rc == HEGEL_OK && !Rf_isNull(label)) rc = hegel_stop_span(ctx, tc, false);
  if (options != NULL && (rc == HEGEL_OK || ENDED(rc))) hegel_date_options_free(ctx, options);
  if (ENDED(rc)) { UNPROTECT(1); return ended(rc); }
  check(rc);
  if (n != XLENGTH(out)) REPROTECT(out = Rf_xlengthgets(out, n), ipx);
  UNPROTECT(1);
  return out;
}

/* As identical() does: NA and NaN each match themselves, but not each other. */
static bool same_element(SEXP x, R_xlen_t i, R_xlen_t j) {
  switch (TYPEOF(x)) {
  case INTSXP:  return INTEGER(x)[i] == INTEGER(x)[j];
  case LGLSXP:  return LOGICAL(x)[i] == LOGICAL(x)[j];
  case STRSXP:  return STRING_ELT(x, i) == STRING_ELT(x, j); /* R keeps one copy */
  default: {
    double a = REAL(x)[i], b = REAL(x)[j];
    if (isnan(a) || isnan(b)) return isnan(a) && isnan(b) && R_IsNA(a) == R_IsNA(b);
    return a == b;
  }
  }
}

/*
 * Draw a list of equally long vectors, one row at a time, so that failures shrink
 * by whole rows. Rows that repeat a value in a unique column are dropped.
 *
 * columns: a list of list(kind, min, max, flags, p, strings, label). The labels
 * tell the engine which values are of the same kind.
 */
SEXP C_draw_rows(SEXP tc_, SEXP columns, SEXP size, SEXP unique, SEXP row_label) {
  hegel_test_case_t *tc = get_ptr(tc_, "test case");
  R_xlen_t ncol = XLENGTH(columns);
  R_xlen_t hi = R_FINITE(REAL(size)[1]) ? (R_xlen_t)REAL(size)[1] : R_XLEN_T_MAX;
  R_xlen_t cap = hi < 8 ? hi : 8, n = 0;

  SEXP out = PROTECT(Rf_allocVector(VECSXP, ncol));
  element_t *e = (element_t *)R_alloc((size_t)ncol + 1, sizeof *e);
  hegel_date_options_t **options =
      (hegel_date_options_t **)R_alloc((size_t)ncol + 1, sizeof *options);
  memset(options, 0, ((size_t)ncol + 1) * sizeof *options);
  uint64_t *labels = (uint64_t *)R_alloc((size_t)ncol + 1, sizeof *labels);
  uint64_t label_row = as_label(row_label);
  hegel_result_t rc = HEGEL_OK;
  for (R_xlen_t j = 0; j < ncol; j++) labels[j] = as_label(VECTOR_ELT(VECTOR_ELT(columns, j), 6));
  for (R_xlen_t j = 0; j < ncol && rc == HEGEL_OK; j++) {
    SEXP col = VECTOR_ELT(columns, j);
    rc = read_element(&e[j], &options[j], VECTOR_ELT(col, 0), VECTOR_ELT(col, 1),
                      VECTOR_ELT(col, 2), VECTOR_ELT(col, 3), VECTOR_ELT(col, 4),
                      VECTOR_ELT(col, 5));
    SET_VECTOR_ELT(out, j, Rf_allocVector(kind_types[e[j].kind], cap));
  }

  hegel_collection_t *coll = NULL;
  if (rc == HEGEL_OK) {
    rc = hegel_new_collection(ctx, tc, (uint64_t)REAL(size)[0],
                              hi == R_XLEN_T_MAX ? UINT64_MAX : (uint64_t)hi, &coll);
  }
  while (rc == HEGEL_OK) {
    bool more = false;
    rc = hegel_collection_more(ctx, tc, coll, &more);
    if (rc != HEGEL_OK || !more) break;
    if (n == cap) {
      cap = cap > hi / 2 ? hi : cap * 2;
      for (R_xlen_t j = 0; j < ncol; j++) {
        SET_VECTOR_ELT(out, j, Rf_xlengthgets(VECTOR_ELT(out, j), cap));
      }
    }
    rc = hegel_start_span(ctx, tc, label_row);
    for (R_xlen_t j = 0; j < ncol && rc == HEGEL_OK; j++) {
      rc = hegel_start_span(ctx, tc, labels[j]);
      if (rc == HEGEL_OK) rc = draw_element(tc, &e[j], VECTOR_ELT(out, j), n);
      if (rc == HEGEL_OK) rc = hegel_stop_span(ctx, tc, false);
    }
    if (rc == HEGEL_OK) rc = hegel_stop_span(ctx, tc, false);
    if (rc != HEGEL_OK) break;

    bool repeated = false;
    for (R_xlen_t k = 0; k < XLENGTH(unique) && !repeated; k++) {
      SEXP x = VECTOR_ELT(out, INTEGER(unique)[k] - 1);
      for (R_xlen_t i = 0; i < n && !repeated; i++) repeated = same_element(x, i, n);
    }
    if (repeated) rc = hegel_collection_reject(ctx, tc, coll, NULL);
    else n++;
  }
  /* Freeing would clear the error message, so only free on success or a stop. */
  if (rc == HEGEL_OK || ENDED(rc)) {
    if (coll != NULL) hegel_collection_free(ctx, coll);
    for (R_xlen_t j = 0; j < ncol; j++) {
      if (options[j] != NULL) hegel_date_options_free(ctx, options[j]);
    }
  }
  if (ENDED(rc)) { UNPROTECT(1); return ended(rc); }
  check(rc);
  for (R_xlen_t j = 0; j < ncol; j++) {
    if (XLENGTH(VECTOR_ELT(out, j)) != n) {
      SET_VECTOR_ELT(out, j, Rf_xlengthgets(VECTOR_ELT(out, j), n));
    }
  }
  UNPROTECT(1);
  return out;
}

/* A collection driven from R, for lists of arbitrary generators. */
static void coll_finalizer(SEXP x) {
  hegel_collection_t *c = R_ExternalPtrAddr(x);
  if (c != NULL) { hegel_collection_free(ctx, c); R_ClearExternalPtr(x); }
}

static uint64_t as_size(double x, uint64_t if_infinite) {
  return R_FINITE(x) ? (uint64_t)x : if_infinite;
}

SEXP C_collection_new(SEXP tc, SEXP size) {
  hegel_test_case_t *t = get_ptr(tc, "test case");
  SEXP out = PROTECT(new_ptr(coll_finalizer, tc));
  hegel_collection_t *c = NULL;
  hegel_result_t rc = hegel_new_collection(ctx, t, (uint64_t)REAL(size)[0],
                                           as_size(REAL(size)[1], UINT64_MAX), &c);
  if (ENDED(rc)) { UNPROTECT(1); return ended(rc); }
  check(rc);
  R_SetExternalPtrAddr(out, c);
  UNPROTECT(1);
  return out;
}

SEXP C_collection_more(SEXP tc, SEXP coll) {
  bool more = false;
  hegel_result_t rc = hegel_collection_more(ctx, get_ptr(tc, "test case"),
                                            get_ptr(coll, "collection"), &more);
  if (ENDED(rc)) return ended(rc);
  check(rc);
  return Rf_ScalarLogical(more);
}

/* Drop the last element, such as a duplicate in a unique collection. */
SEXP C_collection_reject(SEXP tc, SEXP coll) {
  hegel_result_t rc = hegel_collection_reject(ctx, get_ptr(tc, "test case"),
                                              get_ptr(coll, "collection"), NULL);
  if (ENDED(rc)) return ended(rc);
  check(rc);
  return Rf_ScalarLogical(TRUE);
}

SEXP C_collection_free(SEXP coll) { coll_finalizer(coll); return R_NilValue; }

/*
 * A state machine: the engine chooses which action R runs next.
 *
 * It works in rounds. With one worker, a round is one action, but the engine may
 * give another after a rejected one, so keep asking until it says the round is
 * over. Each round is a span, which lets the engine shrink away whole actions.
 */
typedef struct {
  hegel_state_machine_t *machine;
  bool in_round, rejected;
} machine_t;

static void machine_finalizer(SEXP x) {
  machine_t *m = R_ExternalPtrAddr(x);
  if (m == NULL) return;
  hegel_state_machine_free(ctx, m->machine);
  free(m);
  R_ClearExternalPtr(x);
}

SEXP C_machine_new(SEXP tc, SEXP names, SEXP weights, SEXP steps) {
  hegel_test_case_t *t = get_ptr(tc, "test case");
  SEXP out = PROTECT(new_ptr(machine_finalizer, tc));
  machine_t *m = calloc(1, sizeof *m);
  if (m == NULL) Rf_error("Out of memory.");
  R_SetExternalPtrAddr(out, m);

  const int64_t group = 0;
  int64_t workers = 0;
  hegel_result_t rc =
      hegel_new_state_machine(ctx, t, 1, 1, (int64_t)Rf_asReal(steps), &m->machine);
  for (R_xlen_t i = 0; rc == HEGEL_OK && i < XLENGTH(names); i++) {
    SEXP name = PROTECT(Rf_ScalarString(STRING_ELT(names, i)));
    rc = hegel_state_machine_add_rule(ctx, t, m->machine, as_hegel_string(name),
                                      REAL(weights)[i], &group, 1);
    UNPROTECT(1);
  }
  if (rc == HEGEL_OK) rc = hegel_state_machine_start(ctx, t, m->machine, &workers);
  UNPROTECT(1);
  if (ENDED(rc)) return ended(rc);
  check(rc);
  return out;
}

/* Index of the next action, from 1, or 0 when there are no more. `rejected` says
 * whether the last one was. */
SEXP C_machine_next(SEXP tc, SEXP machine, SEXP label, SEXP rejected) {
  hegel_test_case_t *t = get_ptr(tc, "test case");
  machine_t *m = get_ptr(machine, "state machine");
  uint64_t round = as_label(label);
  hegel_result_t rc = HEGEL_OK;
  int64_t rule = HEGEL_STATE_MACHINE_DONE;

  if (m->in_round && Rf_asLogical(rejected) == TRUE) {
    m->rejected = true;
    rc = hegel_state_machine_rule_rejected(ctx, t, m->machine, 0);
  }
  while (rc == HEGEL_OK) {
    if (!m->in_round) {
      int64_t group = 0, workers = 0;
      rc = hegel_start_span(ctx, t, round);
      if (rc == HEGEL_OK) rc = hegel_state_machine_next_group(ctx, t, m->machine, &group, &workers);
      if (rc != HEGEL_OK) break;
      if (group == HEGEL_STATE_MACHINE_DONE) {
        rc = hegel_stop_span(ctx, t, false);
        break;
      }
      m->in_round = true;
      m->rejected = false;
    }
    rc = hegel_state_machine_next_rule(ctx, t, m->machine, 0, &rule);
    if (rc != HEGEL_OK || rule != HEGEL_STATE_MACHINE_DONE) break;
    rc = hegel_stop_span(ctx, t, m->rejected);
    m->in_round = false;
  }
  if (ENDED(rc)) return ended(rc);
  check(rc);
  return Rf_ScalarInteger(rule == HEGEL_STATE_MACHINE_DONE ? 0 : (int)rule + 1);
}

SEXP C_machine_free(SEXP machine) { machine_finalizer(machine); return R_NilValue; }

/*
 * Recursive values. The engine decides where to branch, and when a value has grown
 * too big and has to be started again.
 */
#define RETRY (-1)

static void recursion_finalizer(SEXP x) {
  hegel_recursion_t *r = R_ExternalPtrAddr(x);
  if (r != NULL) { hegel_recursion_free(ctx, r); R_ClearExternalPtr(x); }
}

SEXP C_recursion_new(SEXP tc, SEXP max_depth, SEXP max_leaves) {
  hegel_test_case_t *t = get_ptr(tc, "test case");
  SEXP out = PROTECT(new_ptr(recursion_finalizer, tc));
  hegel_recursion_t *r = NULL;
  hegel_result_t rc = hegel_new_recursion(ctx, t, (uint64_t)Rf_asReal(max_depth),
                                          (uint64_t)Rf_asReal(max_leaves), &r);
  if (ENDED(rc)) { UNPROTECT(1); return ended(rc); }
  check(rc);
  R_SetExternalPtrAddr(out, r);
  UNPROTECT(1);
  return out;
}

/* What to draw at this depth: 1 for a branch, 0 for a leaf, or RETRY. */
SEXP C_recursion_step(SEXP tc, SEXP recursion, SEXP depth) {
  hegel_test_case_t *t = get_ptr(tc, "test case");
  hegel_recursion_t *r = get_ptr(recursion, "recursive value");
  bool branch = false;
  hegel_result_t rc = hegel_recursion_branch(ctx, t, r, (uint64_t)Rf_asInteger(depth), &branch);
  if (rc == HEGEL_OK && !branch) rc = hegel_recursion_leaf(ctx, t, r);
  if (rc == HEGEL_E_RETRY) return Rf_ScalarInteger(RETRY);
  if (ENDED(rc)) return ended(rc);
  check(rc);
  return Rf_ScalarInteger(branch);
}

/* The value is complete. Gives 0 to keep it, or RETRY. */
SEXP C_recursion_finish(SEXP tc, SEXP recursion) {
  hegel_result_t rc = hegel_recursion_finish(ctx, get_ptr(tc, "test case"),
                                             get_ptr(recursion, "recursive value"));
  if (rc == HEGEL_E_RETRY) return Rf_ScalarInteger(RETRY);
  if (ENDED(rc)) return ended(rc);
  check(rc);
  return Rf_ScalarInteger(0);
}

/* Give up on an attempt that C_recursion_step() said to retry. */
SEXP C_recursion_retry(SEXP tc, SEXP recursion) {
  hegel_result_t rc = hegel_recursion_retry(ctx, get_ptr(tc, "test case"),
                                            get_ptr(recursion, "recursive value"));
  if (ENDED(rc)) return ended(rc);
  check(rc);
  return Rf_ScalarLogical(TRUE);
}

SEXP C_recursion_free(SEXP recursion) { recursion_finalizer(recursion); return R_NilValue; }

SEXP C_label(SEXP name) {
  uint64_t label = 0;
  check(hegel_label_from_name(ctx, as_hegel_string(name), &label));
  SEXP out = PROTECT(Rf_allocVector(RAWSXP, sizeof label));
  memcpy(RAW(out), &label, sizeof label);
  UNPROTECT(1);
  return out;
}

/* Spans tell the shrinker which draws belong together. */
SEXP C_span_start(SEXP tc, SEXP label) {
  hegel_result_t rc = hegel_start_span(ctx, get_ptr(tc, "test case"), as_label(label));
  if (ENDED(rc)) return ended(rc);
  check(rc);
  return Rf_ScalarLogical(TRUE);
}

SEXP C_span_stop(SEXP tc, SEXP discard) {
  hegel_result_t rc = hegel_stop_span(ctx, get_ptr(tc, "test case"), Rf_asLogical(discard) == TRUE);
  if (ENDED(rc)) return ended(rc);
  check(rc);
  return Rf_ScalarLogical(TRUE);
}

/* ---- Strings and bytes ------------------------------------------------- */

static const hegel_string_t *as_string_array(SEXP x) {
  if (Rf_isNull(x)) return NULL; /* no restriction; an empty vector is not NULL */
  R_xlen_t n = XLENGTH(x);
  hegel_string_t *out = (hegel_string_t *)R_alloc((size_t)n + 1, sizeof *out);
  for (R_xlen_t i = 0; i < n; i++) {
    out[i].data = Rf_translateCharUTF8(STRING_ELT(x, i));
    out[i].len = strlen(out[i].data);
  }
  return out;
}

SEXP C_text_generator(SEXP size, SEXP codec, SEXP codepoints, SEXP categories,
                      SEXP exclude_categories, SEXP include, SEXP exclude) {
  SEXP out = PROTECT(new_ptr(strgen_finalizer, R_NilValue));
  hegel_string_t codec_ = {"", 0};
  if (!Rf_isNull(codec)) codec_ = as_hegel_string(codec);
  hegel_string_generator_t *g = NULL;
  check(hegel_string_generator_text(
    ctx, (uint64_t)REAL(size)[0], as_size(REAL(size)[1], HEGEL_MAX_SIZE_DEFAULT),
    Rf_isNull(codec) ? NULL : &codec_,
    (uint32_t)REAL(codepoints)[0], (uint32_t)REAL(codepoints)[1],
    as_string_array(categories), (size_t)Rf_xlength(categories),
    as_string_array(exclude_categories), (size_t)Rf_xlength(exclude_categories),
    as_hegel_string(include), as_hegel_string(exclude), &g));
  R_SetExternalPtrAddr(out, g);
  UNPROTECT(1);
  return out;
}

SEXP C_regex_generator(SEXP pattern, SEXP fullmatch, SEXP alphabet) {
  SEXP out = PROTECT(new_ptr(strgen_finalizer, R_NilValue));
  hegel_string_generator_t *g = NULL;
  check(hegel_string_generator_regex(ctx, as_hegel_string(pattern), Rf_asLogical(fullmatch) == TRUE,
                                     get_ptr(alphabet, "string generator"), &g));
  R_SetExternalPtrAddr(out, g);
  UNPROTECT(1);
  return out;
}

/* kind: 0 email, 1 url, 2 domain */
SEXP C_net_generator(SEXP kind, SEXP max_length) {
  SEXP out = PROTECT(new_ptr(strgen_finalizer, R_NilValue));
  hegel_string_generator_t *g = NULL;
  switch (Rf_asInteger(kind)) {
  case 0: check(hegel_string_generator_email(ctx, &g)); break;
  case 1: check(hegel_string_generator_url(ctx, &g)); break;
  default: check(hegel_string_generator_domain(ctx, (uint64_t)Rf_asReal(max_length), &g));
  }
  R_SetExternalPtrAddr(out, g);
  UNPROTECT(1);
  return out;
}

static void grammar_finalizer(SEXP x) {
  hegel_grammar_t *g = R_ExternalPtrAddr(x);
  if (g != NULL) { hegel_grammar_free(ctx, g); R_ClearExternalPtr(x); }
}

/* sizes: the most characters and the deepest nesting, or 0 for the defaults. */
SEXP C_grammar_new(SEXP text, SEXP start, SEXP sizes, SEXP alphabet) {
  SEXP out = PROTECT(new_ptr(grammar_finalizer, R_NilValue));
  hegel_string_t text_ = as_hegel_string(text), start_ = {"", 0}, path;
  if (!Rf_isNull(start)) start_ = as_hegel_string(start);
  hegel_string_generator_t *letters = get_ptr(alphabet, "string generator");
  hegel_grammar_builder_t *builder = NULL;
  hegel_grammar_t *g = NULL;
  /* From here to the last free, nothing may call an R function that can fail. */
  hegel_result_t rc = hegel_grammar_builder_new(ctx, text_, &builder);
  /* Imports come from the grammars that the engine has built in. */
  for (size_t i = 0; rc == HEGEL_OK; i++) {
    rc = hegel_grammar_builder_file(ctx, builder, i, &path);
    if (rc == HEGEL_E_NOT_FOUND) { rc = HEGEL_OK; break; }
    if (rc == HEGEL_OK) rc = hegel_grammar_builder_provide(ctx, builder, i, NULL);
  }
  if (rc == HEGEL_OK) {
    rc = hegel_grammar_new(ctx, builder, Rf_isNull(start) ? NULL : &start_,
                           (uint64_t)REAL(sizes)[0], (uint32_t)REAL(sizes)[1], letters, NULL, 0, &g);
  }
  if (builder != NULL && rc == HEGEL_OK) hegel_grammar_builder_free(ctx, builder);
  else if (builder != NULL) {
    /* Freeing it could clear the message, so keep that first. */
    hegel_string_t err = hegel_context_last_error(ctx);
    char message[1000];
    size_t len = err.len < sizeof message - 1 ? err.len : sizeof message - 1;
    if (err.data != NULL) memcpy(message, err.data, len); else len = 0;
    message[len] = '\0';
    hegel_grammar_builder_free(ctx, builder);
    Rf_error("libhegel error %d: %s", (int)rc, message);
  }
  check(rc);
  R_SetExternalPtrAddr(out, g);
  UNPROTECT(1);
  return out;
}

SEXP C_draw_grammar(SEXP tc, SEXP grammar) {
  hegel_owned_string_t res = {NULL, 0};
  hegel_result_t rc = hegel_generate_grammar(ctx, get_ptr(tc, "test case"),
                                             get_ptr(grammar, "grammar"), 0, &res);
  if (ENDED(rc)) return ended(rc);
  check(rc);
  /* Via R-managed memory, so a failed allocation can't leak `res`. */
  size_t len = res.len;
  char *buf = R_alloc(len + 1, 1);
  if (len > 0) memcpy(buf, res.data, len);
  hegel_owned_string_free(ctx, &res);
  return Rf_ScalarString(Rf_mkCharLenCE(buf, (int)len, CE_UTF8));
}

SEXP C_draw_bytes(SEXP tc, SEXP size) {
  hegel_generate_bytes_result_t res;
  hegel_result_t rc = hegel_generate_bytes(ctx, get_ptr(tc, "test case"), (uint64_t)REAL(size)[0],
                                           as_size(REAL(size)[1], HEGEL_MAX_SIZE_DEFAULT), &res);
  if (ENDED(rc)) return ended(rc);
  check(rc);
  /* Via R-managed memory, so a failed allocation can't leak `res`. */
  size_t len = res.len;
  char *buf = R_alloc(len + 1, 1);
  if (len > 0) memcpy(buf, res.data, len);
  hegel_generate_bytes_result_free(ctx, &res);
  SEXP out = Rf_allocVector(RAWSXP, (R_xlen_t)len);
  if (len > 0) memcpy(RAW(out), buf, len);
  return out;
}

/* kind: 0 for a UUID, or 4 or 6 for an IP address. Returns its bytes. */
SEXP C_draw_fixed_bytes(SEXP tc, SEXP kind, SEXP version) {
  hegel_test_case_t *t = get_ptr(tc, "test case");
  uint8_t bytes[16];
  int k = Rf_asInteger(kind);
  hegel_result_t rc =
      k == 0 ? hegel_generate_uuid(ctx, t, Rf_isNull(version) ? 0 : (uint8_t)Rf_asInteger(version),
                                   !Rf_isNull(version), bytes)
    : k == 4 ? hegel_generate_ipv4(ctx, t, bytes)
             : hegel_generate_ipv6(ctx, t, bytes);
  if (ENDED(rc)) return ended(rc);
  check(rc);
  R_xlen_t n = k == 4 ? 4 : 16;
  SEXP out = Rf_allocVector(RAWSXP, n);
  memcpy(RAW(out), bytes, (size_t)n);
  return out;
}

SEXP C_is_live(SEXP x) {
  return Rf_ScalarLogical(TYPEOF(x) == EXTPTRSXP && R_ExternalPtrAddr(x) != NULL);
}

SEXP C_engine_version(void) {
  hegel_string_t v;
  check(hegel_version(ctx, &v));
  return from_hegel_string(v);
}

/* ---- Registration ------------------------------------------------------ */

#define CALLDEF(name, n) {#name, (DL_FUNC)&name, n}
static const R_CallMethodDef call_methods[] = {
  CALLDEF(C_run_start, 2),       CALLDEF(C_run_free, 1),
  CALLDEF(C_settings_new, 1),    CALLDEF(C_settings_set, 3),
  CALLDEF(C_settings_get, 1),    CALLDEF(C_register_profile, 2),
  CALLDEF(C_settings_set_location, 4),
  CALLDEF(C_set_default_profile, 1), CALLDEF(C_take_output, 0),
  CALLDEF(C_note, 2),            CALLDEF(C_target, 3),
  CALLDEF(C_event, 3),           CALLDEF(C_label, 1),
  CALLDEF(C_collection_reject, 2), CALLDEF(C_text_generator, 7),
  CALLDEF(C_regex_generator, 3), CALLDEF(C_net_generator, 2),
  CALLDEF(C_validate_dates, 3),  CALLDEF(C_validate_timestamps, 3),
  CALLDEF(C_validate_times, 3),  CALLDEF(C_validate_durations, 3),
  CALLDEF(C_grammar_new, 4),     CALLDEF(C_draw_grammar, 2),
  CALLDEF(C_draw_bytes, 2),      CALLDEF(C_draw_fixed_bytes, 3),
  CALLDEF(C_next_case, 2),
  CALLDEF(C_case_done, 3),       CALLDEF(C_run_result, 1),
  CALLDEF(C_draw_rows, 5),       CALLDEF(C_draw_vector, 9),     CALLDEF(C_collection_new, 2),
  CALLDEF(C_collection_more, 2), CALLDEF(C_collection_free, 1),
  CALLDEF(C_span_start, 2),      CALLDEF(C_span_stop, 2),
  CALLDEF(C_recursion_new, 3),   CALLDEF(C_recursion_step, 3),
  CALLDEF(C_recursion_finish, 2), CALLDEF(C_recursion_retry, 2),
  CALLDEF(C_recursion_free, 1),
  CALLDEF(C_machine_new, 4),     CALLDEF(C_machine_next, 4),
  CALLDEF(C_machine_free, 1),    CALLDEF(C_is_live, 1),
  CALLDEF(C_engine_version, 0),  {NULL, NULL, 0}
};

void R_init_hegel(DllInfo *dll) {
  R_registerRoutines(dll, NULL, call_methods, NULL, NULL);
  R_useDynamicSymbols(dll, FALSE);
  R_forceSymbols(dll, TRUE);
  ctx = hegel_context_new();
  const hegel_string_t name = {"hegel-r.element", 15};
  if (ctx != NULL) hegel_label_from_name(ctx, name, &label_element);
}
