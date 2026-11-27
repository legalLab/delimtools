/*
 * graph_r.cpp -- connected components of a graph given as an edge list.
 *
 * components_call(n, from, to)
 *   n     integer  number of nodes (1..n)
 *   from  integer  1-based edge ends
 *   to    integer  1-based edge ends (same length as from)
 *
 * Returns an integer vector of length n with the component of each node,
 * numbered 1, 2, ... in the order in which components are first met when
 * scanning the nodes 1..n.  Union-find with path halving and union by
 * size, so the cost is almost linear in n + number of edges.
 */

#include "shared_r.h"

#include <utility>
#include <vector>

using namespace delimtools;

namespace {

int find_root(std::vector<int>& parent, int x)
{
  while (parent[(size_t)x] != x) {
    parent[(size_t)x] = parent[(size_t)parent[(size_t)x]];
    x = parent[(size_t)x];
  }
  return x;
}

SEXP components(SEXP n_r, SEXP from_r, SEXP to_r)
{
  const int n = Rf_asInteger(n_r);
  if (n == NA_INTEGER || n < 0) throw RError("components: n must be a non-negative integer");
  const R_xlen_t m = Rf_xlength(from_r);
  if (Rf_xlength(to_r) != m) throw RError("components: 'from' and 'to' differ in length");
  const int* from = INTEGER(from_r);
  const int* to = INTEGER(to_r);

  std::vector<int> parent((size_t)n), size((size_t)n, 1);
  for (int i = 0; i < n; i++) parent[(size_t)i] = i;

  for (R_xlen_t e = 0; e < m; e++) {
    const int a = from[e], b = to[e];
    if (a == NA_INTEGER || b == NA_INTEGER || a < 1 || b < 1 || a > n || b > n)
      throw RError("components: edge ends must be in 1..n");
    int ra = find_root(parent, a - 1), rb = find_root(parent, b - 1);
    if (ra == rb) continue;
    if (size[(size_t)ra] < size[(size_t)rb]) std::swap(ra, rb);
    parent[(size_t)rb] = ra;
    size[(size_t)ra] += size[(size_t)rb];
  }

  SEXP out = PROTECT(Rf_allocVector(INTSXP, n));
  int* id = INTEGER(out);
  std::vector<int> label((size_t)n, 0);
  int next = 0;
  for (int i = 0; i < n; i++) {
    const int r = find_root(parent, i);
    if (label[(size_t)r] == 0) label[(size_t)r] = ++next;
    id[i] = label[(size_t)r];
  }
  UNPROTECT(1);
  return out;
}

} // namespace

extern "C" SEXP components_call(SEXP n_r, SEXP from_r, SEXP to_r)
{
  return guarded_call([&] { return components(n_r, from_r, to_r); });
}
