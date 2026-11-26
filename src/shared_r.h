/*
 * shared_r.h -- small R/C++ glue shared by all delimitation engines.
 *
 * Nothing in here is specific to ABGD, ASAP, GMYC or mPTP.  Each engine
 * uses these helpers independently; no engine depends on another.
 */
#ifndef DELIMTOOLS_SHARED_R_H
#define DELIMTOOLS_SHARED_R_H

#include <cstdio>
#include <exception>
#include <initializer_list>
#include <stdexcept>
#include <string>

#define R_NO_REMAP
#include <R.h>
#include <Rinternals.h>

namespace delimtools {

/* An error whose message is forwarded verbatim to Rf_error(). */
class RError : public std::runtime_error {
public:
  explicit RError(const std::string& msg) : std::runtime_error(msg) {}
};

/*
 * Run `body` (which returns a SEXP) and turn any C++ exception into an R
 * error.  Rf_error() longjmps, so it is only called once every C++ object
 * created inside `body` has been destroyed; the message is copied into a
 * plain char array first so nothing with a destructor is alive at the jump.
 */
template <class F>
SEXP guarded_call(F&& body)
{
  char msg[2048];
  try {
    return body();
  } catch (const std::exception& e) {
    std::snprintf(msg, sizeof(msg), "%s", e.what());
  } catch (...) {
    std::snprintf(msg, sizeof(msg), "%s", "unknown C++ exception");
  }
  Rf_error("%s", msg);
  return R_NilValue; /* not reached */
}

/*
 * Allocate a generic vector with the given element names.  Like
 * Rf_allocVector(), the result is returned unprotected: the caller must
 * PROTECT it (and UNPROTECT it once).
 */
inline SEXP alloc_named_list(std::initializer_list<const char*> names)
{
  const R_xlen_t n = static_cast<R_xlen_t>(names.size());
  SEXP lst = PROTECT(Rf_allocVector(VECSXP, n));
  SEXP nms = PROTECT(Rf_allocVector(STRSXP, n));
  R_xlen_t i = 0;
  for (const char* nm : names) SET_STRING_ELT(nms, i++, Rf_mkChar(nm));
  Rf_setAttrib(lst, R_NamesSymbol, nms);
  UNPROTECT(2);
  return lst;
}

} // namespace delimtools

#endif
