/*
 * shared_r.h -- small R/C++ glue shared by all delimitation engines.
 *
 * Nothing in here is specific to ABGD, ASAP, GMYC or mPTP.  Each engine
 * uses these helpers independently; no engine depends on another.
 */
#ifndef DELIMTOOLS_SHARED_R_H
#define DELIMTOOLS_SHARED_R_H

#include <csetjmp>
#include <cstdarg>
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
 * An R error, warning-as-error or interrupt raised while C++ code was
 * calling back into R (see r_eval()).  guarded_call() catches it once every
 * C++ object has been destroyed and resumes R's unwinding.
 */
class RUnwind : public std::exception {
public:
  const char* what() const noexcept override { return "R unwind"; }
};

namespace detail {

/* One continuation token, kept for the session (as cpp11 does). */
inline SEXP unwind_token()
{
  static SEXP token = [] {
    SEXP t = R_MakeUnwindCont();
    R_PreserveObject(t);
    return t;
  }();
  return token;
}

struct EvalData {
  SEXP call;
  SEXP env;
};
inline SEXP eval_body(void* data)
{
  EvalData* d = static_cast<EvalData*>(data);
  return Rf_eval(d->call, d->env);
}
inline void eval_cleanup(void* jmpbuf, Rboolean jump)
{
  if (jump) std::longjmp(*static_cast<std::jmp_buf*>(jmpbuf), 1);
}

/* Text written by the engines that does not yet end in a newline:
 * [0] messages, [1] warnings. */
inline std::string& pending(int type)
{
  static std::string buf[2];
  return buf[type];
}

} // namespace detail

/*
 * Evaluate an R call from C++.  If R unwinds (an error, a warning turned
 * into an error, an interrupt, or a restart such as the one
 * suppressMessages() uses, which never happens for messages), the jump is
 * caught and turned into an RUnwind exception, so that C++ destructors run;
 * guarded_call() then resumes it.  Calling handlers (suppressMessages(),
 * withCallingHandlers()) work as usual.  `call` must be protected.
 */
inline void r_eval(SEXP call, SEXP env)
{
  detail::EvalData data{call, env};
  std::jmp_buf jmpbuf;
  if (setjmp(jmpbuf)) throw RUnwind();
  R_UnwindProtect(detail::eval_body, &data, detail::eval_cleanup, &jmpbuf,
                  detail::unwind_token());
}

/* Send one line to delimtools:::.cpp_message(), which reports it with cli:
 * type 0 = message (cli_inform), 1 = warning (cli_warn). */
inline void emit_line(int type, std::string line)
{
  // drop the HTML line breaks of the original web tools
  for (size_t p; (p = line.find("<BR>")) != std::string::npos;) line.erase(p, 4);
  while (!line.empty() && (line.back() == ' ' || line.back() == '\r')) line.pop_back();
  if (line.empty()) return;
  SEXP ns = PROTECT(R_FindNamespace(Rf_mkString("delimtools")));
  SEXP fun = PROTECT(Rf_findFun(Rf_install(".cpp_message"), ns));
  SEXP call = PROTECT(Rf_lang3(fun, Rf_mkString(line.c_str()), Rf_ScalarInteger(type)));
  r_eval(call, ns);
  UNPROTECT(3);
}

/* Report the complete lines of what has been written so far. */
inline void flush_lines(int type, bool all = false)
{
  std::string& buf = detail::pending(type);
  size_t nl;
  while ((nl = buf.find('\n')) != std::string::npos) {
    std::string line = buf.substr(0, nl);
    buf.erase(0, nl + 1);
    emit_line(type, line);
  }
  if (all && !buf.empty()) {
    std::string line;
    line.swap(buf);
    emit_line(type, line);
  }
}

inline void vwrite(int type, const char* fmt, va_list ap)
{
  char small[1024];
  va_list ap2;
  va_copy(ap2, ap);
  const int n = std::vsnprintf(small, sizeof(small), fmt, ap);
  if (n < 0) { va_end(ap2); return; }
  if ((size_t)n < sizeof(small)) {
    detail::pending(type) += small;
  } else {
    std::string big((size_t)n + 1, '\0');
    std::vsnprintf(&big[0], big.size(), fmt, ap2);
    big.resize((size_t)n);
    detail::pending(type) += big;
  }
  va_end(ap2);
  flush_lines(type);
}

/*
 * printf-style output of the engines, reported through cli line by line
 * (text without a final newline waits for the rest of its line):
 * r_printf() as messages, r_warnf() as warnings.  Use them only inside
 * guarded_call().
 */
inline void r_printf(const char* fmt, ...)
{
  va_list ap;
  va_start(ap, fmt);
  vwrite(0, fmt, ap);
  va_end(ap);
}
inline void r_warnf(const char* fmt, ...)
{
  va_list ap;
  va_start(ap, fmt);
  vwrite(1, fmt, ap);
  va_end(ap);
}

/* Check for a user interrupt without jumping over C++ destructors; an
 * interrupt becomes an "interrupted" error. */
inline void check_user_interrupt()
{
  struct Cb { static void fn(void*) { R_CheckUserInterrupt(); } };
  if (!R_ToplevelExec(Cb::fn, nullptr)) throw RError("interrupted");
}

/*
 * Run `body` (which returns a SEXP) and turn any C++ exception into an R
 * error.  Rf_error() longjmps, so it is only called once every C++ object
 * created inside `body` has been destroyed; the message is copied into a
 * plain char array first so nothing with a destructor is alive at the jump.
 * Output still pending from r_printf()/r_warnf() is reported first; an
 * RUnwind resumes R's own unwinding.
 */
template <class F>
SEXP guarded_call(F&& body)
{
  char msg[2048];
  bool unwind = false;
  try {
    SEXP res = PROTECT(body());
    flush_lines(0, true);
    flush_lines(1, true);
    UNPROTECT(1);
    return res;
  } catch (const RUnwind&) {
    unwind = true;
  } catch (const std::exception& e) {
    std::snprintf(msg, sizeof(msg), "%s", e.what());
  } catch (...) {
    std::snprintf(msg, sizeof(msg), "%s", "unknown C++ exception");
  }
  if (unwind) {
    detail::pending(0).clear();
    detail::pending(1).clear();
    R_ContinueUnwind(detail::unwind_token());
  } else {
    try {
      flush_lines(0, true);
      flush_lines(1, true);
    } catch (const RUnwind&) {
      detail::pending(0).clear();
      detail::pending(1).clear();
      R_ContinueUnwind(detail::unwind_token());
    } catch (...) {
    }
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
