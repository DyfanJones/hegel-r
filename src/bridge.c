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

/* The engine reports through the result API, so its progress text is dropped. */
static void discard_output(void *user_data, const char *line, size_t len) {
  (void)user_data; (void)line; (void)len;
}

static hegel_string_t as_hegel_string(SEXP x) {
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

/* ---- Runs -------------------------------------------------------------- */

/* seed: NULL for a random seed. blob: NULL to explore, or a string to replay. */
SEXP C_run_start(SEXP tests, SEXP seed, SEXP blob, SEXP all_failures) {
  /* Allocated first, so an allocation failure can't strand a run. */
  SEXP out = PROTECT(R_MakeExternalPtr(NULL, R_NilValue, R_NilValue));
  R_RegisterCFinalizerEx(out, run_finalizer, TRUE);
  hegel_string_t replay = {"", 0};
  if (!Rf_isNull(blob)) replay = as_hegel_string(blob);

  hegel_settings_t *s = NULL;
  check(hegel_settings_new(ctx, &s));
  const hegel_string_t none = {"", 0};
  hegel_result_t rc = hegel_settings_set_test_cases(ctx, s, (uint64_t)Rf_asInteger(tests));
  /* Hegel writes to ./.hegel by default; CRAN packages must not. */
  if (rc == HEGEL_OK) rc = hegel_settings_set_database(ctx, s, &none);
  if (rc == HEGEL_OK) rc = hegel_settings_set_observability(ctx, s, NULL);
  if (rc == HEGEL_OK) rc = hegel_settings_set_derandomize(ctx, s, false);
  if (rc == HEGEL_OK) rc = hegel_settings_set_report_multiple_failures(ctx, s, Rf_asLogical(all_failures) == TRUE);
  if (rc == HEGEL_OK) rc = hegel_settings_set_verbosity(ctx, s, HEGEL_VERBOSITY_QUIET);
  if (rc == HEGEL_OK) {
    bool has_seed = !Rf_isNull(seed);
    uint64_t value = has_seed ? (uint64_t)(int64_t)Rf_asInteger(seed) : 0;
    rc = hegel_settings_set_seed(ctx, s, value, has_seed);
  }
  hegel_run_t *run = NULL;
  if (rc == HEGEL_OK) {
    rc = Rf_isNull(blob)
      ? hegel_run_start(ctx, s, discard_output, NULL, &run)
      : hegel_run_start_blob(ctx, s, replay, discard_output, NULL, &run);
  }
  if (rc != HEGEL_OK) {
    /* Copy the message before freeing the settings overwrites it. */
    char msg[512];
    hegel_string_t err = hegel_context_last_error(ctx);
    snprintf(msg, sizeof msg, "%.*s", (int)err.len, err.data ? err.data : "");
    hegel_settings_free(ctx, s);
    Rf_error("Could not start the run: %s", msg);
  }
  hegel_settings_free(ctx, s);
  R_SetExternalPtrAddr(out, run);
  UNPROTECT(1);
  return out;
}

SEXP C_run_free(SEXP run) { run_finalizer(run); return R_NilValue; }

SEXP C_next_case(SEXP run) {
  hegel_run_t *r = get_ptr(run, "run");
  SEXP out = PROTECT(R_MakeExternalPtr(NULL, R_NilValue, run)); /* keeps run alive */
  R_RegisterCFinalizerEx(out, case_finalizer, TRUE);
  hegel_test_case_t *tc = NULL;
  check(hegel_next_test_case(ctx, r, &tc));
  if (tc == NULL) { UNPROTECT(1); return R_NilValue; }
  R_SetExternalPtrAddr(out, tc);
  UNPROTECT(1);
  return out;
}

SEXP C_wants_output(SEXP tc) {
  bool wants = false;
  check(hegel_test_case_wants_output(ctx, get_ptr(tc, "test case"), &wants));
  return Rf_ScalarLogical(wants);
}

/* origin: groups failures that are the same bug. NULL unless failed. */
SEXP C_case_done(SEXP tc, SEXP status, SEXP origin) {
  hegel_test_case_t *t = get_ptr(tc, "test case");
  if (Rf_isNull(origin)) {
    check(hegel_mark_complete(ctx, t, (uint32_t)Rf_asInteger(status), NULL, NULL, NULL));
  } else {
    hegel_string_t o = as_hegel_string(origin);
    check(hegel_mark_complete(ctx, t, (uint32_t)Rf_asInteger(status), &o, &o, &o));
  }
  case_finalizer(tc);
  return R_NilValue;
}

/* list(status, error, origins, blobs) */
SEXP C_run_result(SEXP run) {
  hegel_run_result_t *res = NULL;
  check(hegel_run_result(ctx, get_ptr(run, "run"), &res));
  hegel_run_status_t status;
  size_t n = 0;
  const hegel_string_t *err = NULL;
  hegel_run_result_status(ctx, res, &status);
  hegel_run_result_failure_count(ctx, res, &n);
  if (status == HEGEL_RUN_STATUS_ERROR) hegel_run_result_error(ctx, res, &err);

  const char *names[] = {"status", "error", "origins", "blobs", ""};
  SEXP out = PROTECT(Rf_mkNamed(VECSXP, names));
  SET_VECTOR_ELT(out, 0, Rf_mkString(status == HEGEL_RUN_STATUS_PASSED ? "passed"
                                     : status == HEGEL_RUN_STATUS_FAILED ? "failed"
                                                                         : "error"));
  SET_VECTOR_ELT(out, 1, err ? from_hegel_string(*err) : Rf_mkString(""));
  SEXP origins = SET_VECTOR_ELT(out, 2, Rf_allocVector(STRSXP, (R_xlen_t)n));
  SEXP blobs = SET_VECTOR_ELT(out, 3, Rf_allocVector(STRSXP, (R_xlen_t)n));
  for (size_t i = 0; i < n; i++) {
    hegel_failure_t *f = NULL;
    if (hegel_run_result_failure(ctx, res, i, &f) != HEGEL_OK) continue;
    hegel_string_t origin = {"", 0};
    const hegel_string_t *blob = NULL;
    hegel_failure_origin(ctx, f, &origin);
    hegel_failure_reproduction_blob(ctx, f, &blob);
    SET_STRING_ELT(origins, (R_xlen_t)i, Rf_mkCharLenCE(origin.data, (int)origin.len, CE_UTF8));
    SET_STRING_ELT(blobs, (R_xlen_t)i,
                   blob ? Rf_mkCharLenCE(blob->data, (int)blob->len, CE_UTF8) : NA_STRING);
    hegel_failure_free(ctx, f);
  }
  hegel_run_result_free(ctx, res);
  UNPROTECT(1);
  return out;
}

/* ---- Drawing vectors --------------------------------------------------- */

typedef enum { DRAW_INTEGER, DRAW_DOUBLE, DRAW_LOGICAL, DRAW_CHARACTER } draw_kind_t;

typedef struct {
  draw_kind_t kind;
  double min, max;
  bool na, nan, inf;
  const hegel_string_generator_t *strings;
} element_t;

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
                              false, false, 5e-324, &v);
    /* Normalise NaN payloads: one could otherwise read as NA in R. */
    REAL(out)[i] = isnan(v) ? R_NaN : v;
    break;
  }
  case DRAW_LOGICAL: {
    bool v = false;
    rc = hegel_generate_boolean(ctx, tc, 0.5, false, false, &v);
    LOGICAL(out)[i] = v;
    break;
  }
  case DRAW_CHARACTER: {
    hegel_owned_string_t s;
    rc = hegel_generate_string(ctx, tc, e->strings, &s);
    if (rc != HEGEL_OK) return rc;
    /* Copy to R-managed memory first, so mkChar failing can't leak `s`. */
    size_t len = s.len;
    const void *vmax = vmaxget();
    char *buf = R_alloc(len + 1, 1);
    memcpy(buf, s.data, len);
    hegel_owned_string_free(ctx, &s);
    SET_STRING_ELT(out, i, Rf_mkCharLenCE(buf, (int)len, CE_UTF8));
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
  case DRAW_DOUBLE:    REAL(out)[i] = NA_REAL; break;
  case DRAW_LOGICAL:   LOGICAL(out)[i] = NA_LOGICAL; break;
  case DRAW_CHARACTER: SET_STRING_ELT(out, i, NA_STRING); break;
  }
  return HEGEL_OK;
}

/* Returns NULL when the engine wants this test case to stop. */
SEXP C_draw_vector(SEXP tc_, SEXP kind, SEXP min, SEXP max, SEXP len, SEXP flags, SEXP strings) {
  hegel_test_case_t *tc = get_ptr(tc_, "test case");
  static const SEXPTYPE types[] = {INTSXP, REALSXP, LGLSXP, STRSXP};
  element_t e;
  e.kind = (draw_kind_t)Rf_asInteger(kind);
  e.min = Rf_asReal(min);
  e.max = Rf_asReal(max);
  e.na = LOGICAL(flags)[0];
  e.nan = LOGICAL(flags)[1];
  e.inf = LOGICAL(flags)[2];
  e.strings = e.kind == DRAW_CHARACTER ? get_ptr(strings, "string generator") : NULL;
  R_xlen_t lo = (R_xlen_t)REAL(len)[0], hi = (R_xlen_t)REAL(len)[1];

  PROTECT_INDEX ipx;
  R_xlen_t cap = lo > 8 ? lo : (hi < 8 ? hi : 8), n = 0;
  SEXP out;
  PROTECT_WITH_INDEX(out = Rf_allocVector(types[e.kind], cap), &ipx);
  hegel_result_t rc = HEGEL_OK;

  if (lo == hi) {
    /* Fixed length: no size for the engine to choose or shrink. */
    for (; n < lo && rc == HEGEL_OK; n++) rc = draw_element(tc, &e, out, n);
  } else {
    hegel_collection_t *coll = NULL;
    rc = hegel_new_collection(ctx, tc, (uint64_t)lo, (uint64_t)hi, &coll);
    while (rc == HEGEL_OK) {
      bool more = false;
      rc = hegel_collection_more(ctx, tc, coll, &more);
      if (rc != HEGEL_OK || !more) break;
      if (n == cap) {
        cap = cap * 2 < hi ? cap * 2 : hi;
        REPROTECT(out = Rf_xlengthgets(out, cap), ipx);
      }
      rc = hegel_start_span(ctx, tc, label_element);
      if (rc == HEGEL_OK) rc = draw_element(tc, &e, out, n);
      if (rc == HEGEL_OK) rc = hegel_stop_span(ctx, tc, false);
      if (rc == HEGEL_OK) n++;
    }
    if (coll != NULL) {
      /* Freeing would clear the error message, so only free on success/stop. */
      if (rc == HEGEL_OK || rc == HEGEL_E_STOP_TEST) hegel_collection_free(ctx, coll);
    }
  }
  if (rc == HEGEL_E_STOP_TEST) { UNPROTECT(1); return R_NilValue; }
  check(rc);
  if (n != XLENGTH(out)) REPROTECT(out = Rf_xlengthgets(out, n), ipx);
  UNPROTECT(1);
  return out;
}

/* A collection driven from R, for lists of arbitrary generators. */
static void coll_finalizer(SEXP x) {
  hegel_collection_t *c = R_ExternalPtrAddr(x);
  if (c != NULL) { hegel_collection_free(ctx, c); R_ClearExternalPtr(x); }
}

SEXP C_collection_new(SEXP tc, SEXP len) {
  hegel_test_case_t *t = get_ptr(tc, "test case");
  SEXP out = PROTECT(R_MakeExternalPtr(NULL, R_NilValue, tc));
  R_RegisterCFinalizerEx(out, coll_finalizer, TRUE);
  hegel_collection_t *c = NULL;
  hegel_result_t rc = hegel_new_collection(ctx, t, (uint64_t)REAL(len)[0], (uint64_t)REAL(len)[1], &c);
  if (rc == HEGEL_E_STOP_TEST) { UNPROTECT(1); return R_NilValue; }
  check(rc);
  R_SetExternalPtrAddr(out, c);
  UNPROTECT(1);
  return out;
}

SEXP C_collection_more(SEXP tc, SEXP coll) {
  bool more = false;
  hegel_result_t rc = hegel_collection_more(ctx, get_ptr(tc, "test case"),
                                            get_ptr(coll, "collection"), &more);
  if (rc == HEGEL_E_STOP_TEST) return R_NilValue;
  check(rc);
  return Rf_ScalarLogical(more);
}

SEXP C_collection_free(SEXP coll) { coll_finalizer(coll); return R_NilValue; }

/* Spans tell the shrinker which draws belong together. */
SEXP C_span_start(SEXP tc) {
  hegel_result_t rc = hegel_start_span(ctx, get_ptr(tc, "test case"), label_element);
  if (rc == HEGEL_E_STOP_TEST) return R_NilValue;
  check(rc);
  return Rf_ScalarLogical(TRUE);
}

SEXP C_span_stop(SEXP tc) {
  hegel_result_t rc = hegel_stop_span(ctx, get_ptr(tc, "test case"), false);
  if (rc == HEGEL_E_STOP_TEST) return R_NilValue;
  check(rc);
  return Rf_ScalarLogical(TRUE);
}

SEXP C_string_generator(SEXP chars, SEXP alphabet) {
  SEXP out = PROTECT(R_MakeExternalPtr(NULL, R_NilValue, R_NilValue));
  R_RegisterCFinalizerEx(out, strgen_finalizer, TRUE);
  hegel_string_t codec = as_hegel_string(alphabet);
  const hegel_string_t none = {"", 0};
  hegel_string_generator_t *g = NULL;
  /* From codepoint 1: R strings can't contain NUL. */
  check(hegel_string_generator_text(ctx, (uint64_t)REAL(chars)[0], (uint64_t)REAL(chars)[1],
                                    &codec, 1, UINT32_MAX, NULL, 0, NULL, 0, none, none, &g));
  R_SetExternalPtrAddr(out, g);
  UNPROTECT(1);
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
  CALLDEF(C_run_start, 4),       CALLDEF(C_run_free, 1),
  CALLDEF(C_next_case, 1),       CALLDEF(C_wants_output, 1),
  CALLDEF(C_case_done, 3),       CALLDEF(C_run_result, 1),
  CALLDEF(C_draw_vector, 7),     CALLDEF(C_collection_new, 2),
  CALLDEF(C_collection_more, 2), CALLDEF(C_collection_free, 1),
  CALLDEF(C_span_start, 1),      CALLDEF(C_span_stop, 1),
  CALLDEF(C_string_generator, 2), CALLDEF(C_is_live, 1),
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
