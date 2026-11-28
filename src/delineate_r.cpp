/*
 * delineate_r.cpp -- speciation-completion model of species delimitation
 * (DELINEATE; Sukumaran, Holder & Knowles 2021) for delineate().
 *
 * The tree is given as ape's edge matrix (1-based; tips 1..n_tips) with the
 * length of every edge; `sp` gives the known species of each tip (0..K-1,
 * or -1 for an unassigned tip).  Along an edge of length t a
 * speciation-completion event occurs with probability 1 - exp(-sigma t);
 * two tips are conspecific iff no event lies on the path between them.
 * Tips of a known species are never separated and tips of different known
 * species never joined.
 *
 * Three entry points:
 *
 * delineate_loglik_call(parent, child, len, n_tips, sp, K, sigma)
 *   log of the total probability of the partitions consistent with the
 *   known species.  Polynomial: the state of a clade is only the known
 *   species of its "open" block (the block still connected to the edge
 *   above), so the cost is O(nodes * K^2).
 *
 * delineate_marginal_call(parent, child, len, n_tips, sp, K, sigma)
 *   for every unassigned tip, the probability (given the known species)
 *   that its species is a new one or each known species: a matrix
 *   n_free x (K + 1), columns new, species 0..K-1.  Inside-outside pass,
 *   O(nodes * K^2 + n_free * depth * K^2).
 *
 * delineate_enum_call(parent, child, len, n_tips, sp, K, sigma, max_memory,
 *                     max_out)
 *   every partition consistent with the known species, from the most to
 *   the least probable, with its log probability: list(logp, membership
 *   (min(n_partitions, max_out) x n_tips matrix of block numbers of the
 *   most probable partitions, numbered by first appearance in tip order),
 *   overflow, n_states).  A partial partition of a clade is a vector of
 *   block labels (0 = open block, 1.. closed blocks numbered by first
 *   appearance) of its unassigned tips and of its known species (all tips
 *   of a known species share a block), so equal partial partitions have
 *   equal keys and are summed.  The number of partitions grows
 *   exponentially with the number of unassigned tips; when the partial
 *   partitions would take more than max_memory GB, the enumeration stops
 *   and overflow is TRUE.
 *
 * Probabilities are rescaled at every node (log scale kept apart), so large
 * trees do not underflow.
 */

#include "shared_r.h"

#include <algorithm>
#include <cmath>
#include <cstdint>
#include <cstring>
#include <limits>
#include <string>
#include <unordered_map>
#include <utility>
#include <vector>

using namespace delimtools;

namespace {

/* ---- tree and constraints ------------------------------------------------ */

struct Model {
  int n_tips = 0, n_nodes = 0, root = -1, K = 0;
  std::vector<int> c1, c2;      // children (0-based), -1 for tips
  std::vector<double> e;        // P(no event) on the edge above each node
  std::vector<int> post;        // postorder (children before parents)
  std::vector<int> sp;          // species of each tip, -1 unassigned
  std::vector<int> parent;      // parent of each node, -1 at the root
  std::vector<char> close_ok;   // [node * S + state]: may the open block close?
  int S = 0;                    // number of open-block states: K + 2
};

/* Open-block states: 0 = no open block, 1 = open with no known species,
 * 2 + k = open with known species k. */
inline int combine(int a, int b)
{
  if (a == 0) return b;
  if (b == 0) return a;
  if (a == 1) return b;
  if (b == 1) return a;
  return a == b ? a : -1;
}

Model read_model(SEXP parent_r, SEXP child_r, SEXP len_r, SEXP n_tips_r, SEXP sp_r,
                 SEXP K_r, SEXP sigma_r)
{
  Model m;
  m.n_tips = Rf_asInteger(n_tips_r);
  m.K = Rf_asInteger(K_r);
  const double sigma = Rf_asReal(sigma_r);
  const R_xlen_t n_edge = Rf_xlength(parent_r);
  if (m.n_tips < 2 || m.K < 0 || ISNAN(sigma) || sigma < 0)
    throw RError("delineate: invalid arguments");
  if (Rf_xlength(child_r) != n_edge || Rf_xlength(len_r) != n_edge ||
      Rf_xlength(sp_r) != m.n_tips || TYPEOF(parent_r) != INTSXP ||
      TYPEOF(child_r) != INTSXP || TYPEOF(len_r) != REALSXP || TYPEOF(sp_r) != INTSXP)
    throw RError("delineate: inconsistent tree arguments");
  m.n_nodes = (int)n_edge + 1;
  m.S = m.K + 2;
  const int* pa = INTEGER(parent_r);
  const int* ch = INTEGER(child_r);
  const double* len = REAL(len_r);

  m.c1.assign((size_t)m.n_nodes, -1);
  m.c2.assign((size_t)m.n_nodes, -1);
  m.parent.assign((size_t)m.n_nodes, -1);
  m.e.assign((size_t)m.n_nodes, 1.0);
  for (R_xlen_t i = 0; i < n_edge; i++) {
    const int p = pa[i] - 1, c = ch[i] - 1;
    if (p < m.n_tips || p >= m.n_nodes || c < 0 || c >= m.n_nodes || m.parent[(size_t)c] != -1)
      throw RError("delineate: invalid edge matrix");
    m.parent[(size_t)c] = p;
    if (m.c1[(size_t)p] < 0) m.c1[(size_t)p] = c;
    else if (m.c2[(size_t)p] < 0) m.c2[(size_t)p] = c;
    else throw RError("delineate: the tree must be binary");
    m.e[(size_t)c] = std::isinf(sigma) ? 0.0 : std::exp(-sigma * len[i]);
  }
  for (int v = 0; v < m.n_nodes; v++) {
    if (v >= m.n_tips && m.c2[(size_t)v] < 0) throw RError("delineate: the tree must be binary");
    if (m.parent[(size_t)v] < 0) {
      if (m.root >= 0) throw RError("delineate: the tree must have a single root");
      m.root = v;
    }
  }

  const int* sp = INTEGER(sp_r);
  m.sp.assign(sp, sp + m.n_tips);
  for (int t = 0; t < m.n_tips; t++)
    if (m.sp[(size_t)t] < -1 || m.sp[(size_t)t] >= m.K) throw RError("delineate: invalid species codes");

  // postorder
  m.post.reserve((size_t)m.n_nodes);
  std::vector<std::pair<int, bool>> stack{{m.root, false}};
  while (!stack.empty()) {
    auto [v, done] = stack.back();
    stack.pop_back();
    if (done || v < m.n_tips) { m.post.push_back(v); continue; }
    stack.push_back({v, true});
    stack.push_back({m.c2[(size_t)v], false});
    stack.push_back({m.c1[(size_t)v], false});
  }

  // an open block holding known species k may close above v only if the
  // clade of v holds every tip of k
  std::vector<int> total((size_t)m.K, 0), cnt((size_t)m.n_nodes * (size_t)m.K, 0);
  for (int t = 0; t < m.n_tips; t++)
    if (m.sp[(size_t)t] >= 0) {
      total[(size_t)m.sp[(size_t)t]]++;
      cnt[(size_t)t * (size_t)m.K + (size_t)m.sp[(size_t)t]] = 1;
    }
  for (int v : m.post)
    if (v >= m.n_tips)
      for (int k = 0; k < m.K; k++)
        cnt[(size_t)v * m.K + k] = cnt[(size_t)m.c1[(size_t)v] * m.K + k] +
                                   cnt[(size_t)m.c2[(size_t)v] * m.K + k];
  m.close_ok.assign((size_t)m.n_nodes * (size_t)m.S, 0);
  for (int v = 0; v < m.n_nodes; v++) {
    m.close_ok[(size_t)v * m.S + 1] = 1;
    for (int k = 0; k < m.K; k++)
      m.close_ok[(size_t)v * m.S + 2 + k] = cnt[(size_t)v * m.K + k] == total[(size_t)k];
  }
  return m;
}

inline int tip_state(const Model& m, int t) { return m.sp[(size_t)t] < 0 ? 1 : 2 + m.sp[(size_t)t]; }

void check_interrupt_cb(void*) { R_CheckUserInterrupt(); }
void check_interrupt()
{
  if (!R_ToplevelExec(check_interrupt_cb, nullptr)) throw RError("interrupted");
}

/* ---- polynomial pass: inside probabilities -------------------------------- */

struct Inside {
  // per node, scaled: bottom (below the edge above the node) and top (above)
  std::vector<double> bottom, top;
  std::vector<double> logscale;   // true value = scaled * exp(logscale)
};

void apply_edge(const Model& m, int v, const double* bottom, double* top)
{
  const int S = m.S;
  const double e = m.e[(size_t)v];
  top[0] = bottom[0];
  for (int s = 1; s < S; s++) {
    top[s] = e * bottom[s];
    if (m.close_ok[(size_t)v * S + s]) top[0] += (1.0 - e) * bottom[s];
  }
}

Inside inside_pass(const Model& m)
{
  const int S = m.S;
  Inside in;
  in.bottom.assign((size_t)m.n_nodes * S, 0.0);
  in.top.assign((size_t)m.n_nodes * S, 0.0);
  in.logscale.assign((size_t)m.n_nodes, 0.0);
  for (int v : m.post) {
    double* b = &in.bottom[(size_t)v * S];
    if (v < m.n_tips) {
      b[tip_state(m, v)] = 1.0;
    } else {
      const int a = m.c1[(size_t)v], c = m.c2[(size_t)v];
      const double* ta = &in.top[(size_t)a * S];
      const double* tc = &in.top[(size_t)c * S];
      for (int x = 0; x < S; x++) {
        if (ta[x] == 0.0) continue;
        for (int y = 0; y < S; y++) {
          const int z = combine(x, y);
          if (z >= 0) b[z] += ta[x] * tc[y];
        }
      }
      double mx = 0.0;
      for (int s = 0; s < S; s++) mx = std::max(mx, b[s]);
      double ls = in.logscale[(size_t)a] + in.logscale[(size_t)c];
      if (mx > 0.0) {
        for (int s = 0; s < S; s++) b[s] /= mx;
        ls += std::log(mx);
      }
      in.logscale[(size_t)v] = ls;
    }
    if (v != m.root) apply_edge(m, v, b, &in.top[(size_t)v * S]);
  }
  return in;
}

double total_log(const Model& m, const Inside& in)
{
  double s = 0.0;
  for (int x = 0; x < m.S; x++) s += in.bottom[(size_t)m.root * m.S + x];
  return s > 0.0 ? std::log(s) + in.logscale[(size_t)m.root] : -std::numeric_limits<double>::infinity();
}

SEXP loglik(SEXP parent_r, SEXP child_r, SEXP len_r, SEXP n_tips_r, SEXP sp_r, SEXP K_r,
            SEXP sigma_r)
{
  const Model m = read_model(parent_r, child_r, len_r, n_tips_r, sp_r, K_r, sigma_r);
  const Inside in = inside_pass(m);
  return Rf_ScalarReal(total_log(m, in));
}

/* ---- inside-outside pass: marginal species of the unassigned tips --------- */

SEXP marginal(SEXP parent_r, SEXP child_r, SEXP len_r, SEXP n_tips_r, SEXP sp_r, SEXP K_r,
              SEXP sigma_r)
{
  const Model m = read_model(parent_r, child_r, len_r, n_tips_r, sp_r, K_r, sigma_r);
  const int S = m.S;
  const Inside in = inside_pass(m);

  // outside, scaled per node: out_top[v][s] = probability of the rest of
  // the tree given that the top of the edge above v has open state s;
  // out_bottom likewise below that edge.  The root's open block simply
  // becomes a species.
  std::vector<double> out_top((size_t)m.n_nodes * S, 0.0), out_bottom((size_t)m.n_nodes * S, 0.0);
  for (int s = 0; s < S; s++) out_bottom[(size_t)m.root * S + s] = 1.0;
  for (auto it = m.post.rbegin(); it != m.post.rend(); ++it) {
    const int v = *it;
    if (v != m.root) {
      const double* ot = &out_top[(size_t)v * S];
      double* ob = &out_bottom[(size_t)v * S];
      const double e = m.e[(size_t)v];
      ob[0] = ot[0];
      for (int s = 1; s < S; s++)
        ob[s] = e * ot[s] + (m.close_ok[(size_t)v * S + s] ? (1.0 - e) * ot[0] : 0.0);
    }
    if (v < m.n_tips) continue;
    const double* ob = &out_bottom[(size_t)v * S];
    for (int side = 0; side < 2; side++) {
      const int c = side ? m.c2[(size_t)v] : m.c1[(size_t)v];
      const int d = side ? m.c1[(size_t)v] : m.c2[(size_t)v];
      const double* td = &in.top[(size_t)d * S];
      double* oc = &out_top[(size_t)c * S];
      double mx = 0.0;
      for (int x = 0; x < S; x++) {
        double acc = 0.0;
        for (int y = 0; y < S; y++) {
          const int z = combine(x, y);
          if (z >= 0) acc += td[y] * ob[z];
        }
        oc[x] = acc;
        mx = std::max(mx, acc);
      }
      if (mx > 0.0)
        for (int x = 0; x < S; x++) oc[x] /= mx;
    }
  }

  // ratio of the true total to the scaled product at the top of v (and at
  // the root's bottom): denominators of the contributions
  auto denom_top = [&](int v) {
    double s = 0.0;
    for (int x = 0; x < S; x++) s += in.top[(size_t)v * S + x] * out_top[(size_t)v * S + x];
    return s;
  };

  std::vector<int> free;
  for (int t = 0; t < m.n_tips; t++)
    if (m.sp[(size_t)t] < 0) free.push_back(t);
  const int n_free = (int)free.size();
  SEXP res = PROTECT(Rf_allocMatrix(REALSXP, n_free, m.K + 1));
  double* r = REAL(res);
  std::fill(r, r + (size_t)n_free * (m.K + 1), 0.0);

  // result column of an open state: 0 = new species, 1 + k = known k
  auto col_of = [](int s) { return s == 1 ? 0 : s - 1; };

  std::vector<double> hb((size_t)S), ht((size_t)S), nb((size_t)S);
  for (int f = 0; f < n_free; f++) {
    // hb: inside mass, scaled as in.bottom, of the configurations in which
    // the free tip is in the open block
    int v = free[(size_t)f];
    std::fill(hb.begin(), hb.end(), 0.0);
    hb[1] = 1.0;
    while (true) {
      if (v == m.root) {
        double den = 0.0;
        for (int x = 0; x < S; x++) den += in.bottom[(size_t)v * S + x];
        if (den > 0.0)
          for (int s = 1; s < S; s++) r[f + (size_t)n_free * col_of(s)] += hb[s] / den;
        break;
      }
      const double e = m.e[(size_t)v];
      const double den = denom_top(v);
      if (den > 0.0)
        for (int s = 1; s < S; s++)
          if (m.close_ok[(size_t)v * S + s])
            r[f + (size_t)n_free * col_of(s)] +=
                hb[s] * (1.0 - e) * out_top[(size_t)v * S] / den;
      for (int s = 0; s < S; s++) ht[s] = s ? e * hb[s] : 0.0;
      // up to the parent, with the sibling's inside top
      const int p = m.parent[(size_t)v];
      const int d = m.c1[(size_t)p] == v ? m.c2[(size_t)p] : m.c1[(size_t)p];
      const double* td = &in.top[(size_t)d * S];
      std::fill(nb.begin(), nb.end(), 0.0);
      for (int x = 1; x < S; x++) {
        if (ht[x] == 0.0) continue;
        for (int y = 0; y < S; y++) {
          const int z = combine(x, y);
          if (z >= 0) nb[z] += ht[x] * td[y];
        }
      }
      // rescale as in.bottom[p] was
      const double fac = std::exp(in.logscale[(size_t)p] - in.logscale[(size_t)v] -
                                  in.logscale[(size_t)d]);
      for (int s = 0; s < S; s++) hb[s] = nb[s] / fac;
      v = p;
    }
  }
  UNPROTECT(1);
  return res;
}

/* ---- enumeration of the partitions ---------------------------------------- */

struct Entry {
  double p;
  int state;     // open-block state, as above
  int nclosed;   // number of closed blocks
};
using Map = std::unordered_map<std::string, Entry>;
using Lab = std::uint16_t;

inline void add(Map& map, const std::string& key, double p, int state, int nclosed)
{
  if (p <= 0.0) return;
  auto it = map.find(key);
  if (it == map.end()) map.emplace(key, Entry{p, state, nclosed});
  else it->second.p += p;
}

inline size_t n_labels(const std::string& key) { return key.size() / sizeof(Lab); }
inline Lab get_label(const std::string& key, size_t i)
{
  Lab x;
  std::memcpy(&x, key.data() + i * sizeof(Lab), sizeof(Lab));
  return x;
}
inline void set_label(std::string& key, size_t i, Lab x)
{
  std::memcpy(&key[i * sizeof(Lab)], &x, sizeof(Lab));
}

/* Close the open block (label 0) into a closed block and renumber the closed
 * blocks by first appearance. */
std::string close_open(const std::string& key, int nclosed, std::vector<int>& relabel)
{
  relabel.assign((size_t)nclosed + 1, -1);
  std::string out(key.size(), '\0');
  int next = 1;
  for (size_t i = 0, n = n_labels(key); i < n; i++) {
    const Lab l = get_label(key, i);
    if (relabel[l] < 0) relabel[l] = next++;
    set_label(out, i, (Lab)relabel[l]);
  }
  return out;
}

Map edge_map(const Model& m, int v, const Map& in)
{
  const double e = m.e[(size_t)v];
  Map out;
  out.reserve(in.size() * 2);
  std::vector<int> relabel;
  for (const auto& [key, en] : in) {
    if (en.state == 0) { add(out, key, en.p, 0, en.nclosed); continue; }
    if (e > 0.0) add(out, key, en.p * e, en.state, en.nclosed);
    if (e < 1.0 && m.close_ok[(size_t)v * m.S + en.state])
      add(out, close_open(key, en.nclosed, relabel), en.p * (1.0 - e), 0, en.nclosed + 1);
  }
  return out;
}

/* Approximate memory of a map entry with a key of `bytes` bytes (node,
 * bucket and key storage of std::unordered_map<std::string, Entry>). */
inline double entry_bytes(size_t bytes) { return 96.0 + (bytes > 15 ? (double)bytes + 16.0 : 0.0); }

SEXP enumerate(SEXP parent_r, SEXP child_r, SEXP len_r, SEXP n_tips_r, SEXP sp_r, SEXP K_r,
               SEXP sigma_r, SEXP max_memory_r, SEXP max_out_r)
{
  const Model m = read_model(parent_r, child_r, len_r, n_tips_r, sp_r, K_r, sigma_r);
  const double max_bytes = Rf_asReal(max_memory_r) * 1024.0 * 1024.0 * 1024.0;
  const double max_out = Rf_asReal(max_out_r);
  if (m.n_tips >= 65535 || max_bytes <= 0.0) {   // labels are 16-bit: no enumeration
    SEXP res = PROTECT(alloc_named_list({"logp", "membership", "overflow", "n_states"}));
    SET_VECTOR_ELT(res, 0, Rf_allocVector(REALSXP, 0));
    SET_VECTOR_ELT(res, 1, Rf_allocMatrix(INTSXP, 0, m.n_tips));
    SET_VECTOR_ELT(res, 2, Rf_ScalarLogical(TRUE));
    SET_VECTOR_ELT(res, 3, Rf_ScalarReal(0.0));
    UNPROTECT(1);
    return res;
  }

  // Key of a partial partition of a clade: one label per unassigned tip of
  // the clade (in clade order), then one per known species present in the
  // clade (in species order); all tips of a known species share a block.
  std::vector<Map> maps((size_t)m.n_nodes);
  std::vector<std::vector<int>> free((size_t)m.n_nodes), spp((size_t)m.n_nodes);
  std::vector<double> logscale((size_t)m.n_nodes, 0.0);
  bool overflow = false;
  double n_states = 0.0;
  long long work = 0;
  std::vector<int> relabel;
  std::vector<std::pair<int, int>> src;   // per species position: (child, index)

  for (int v : m.post) {
    if (v < m.n_tips) {
      std::string key(sizeof(Lab), '\0');
      maps[(size_t)v].emplace(key, Entry{1.0, tip_state(m, v), 0});
      if (m.sp[(size_t)v] < 0) free[(size_t)v] = {v};
      else spp[(size_t)v] = {m.sp[(size_t)v]};
      continue;
    }
    const int a = m.c1[(size_t)v], c = m.c2[(size_t)v];
    const Map A = edge_map(m, a, maps[(size_t)a]);
    Map().swap(maps[(size_t)a]);
    const Map B = edge_map(m, c, maps[(size_t)c]);
    Map().swap(maps[(size_t)c]);

    // layout of the merged key
    const std::vector<int>&sa = spp[(size_t)a], &sb = spp[(size_t)c];
    const size_t fa = free[(size_t)a].size(), fb = free[(size_t)c].size();
    src.clear();
    std::vector<int> su;
    for (size_t x = 0, y = 0; x < sa.size() || y < sb.size();) {
      if (y == sb.size() || (x < sa.size() && sa[x] < sb[y])) { su.push_back(sa[x]); src.push_back({0, (int)(fa + x)}); x++; }
      else if (x == sa.size() || sb[y] < sa[x]) { su.push_back(sb[y]); src.push_back({1, (int)(fb + y)}); y++; }
      else { su.push_back(sa[x]); src.push_back({0, (int)(fa + x)}); x++; y++; }
    }
    const size_t len = fa + fb + su.size();
    const double child_bytes =
        (double)A.size() * entry_bytes(A.empty() ? 0 : A.begin()->first.size()) +
        (double)B.size() * entry_bytes(B.empty() ? 0 : B.begin()->first.size());
    const double per_entry = entry_bytes(len * sizeof(Lab));

    Map& M = maps[(size_t)v];
    M.reserve((size_t)std::min<double>((double)A.size() * (double)B.size(),
                                       std::max(0.0, (max_bytes - child_bytes) / per_entry)) + 1);
    std::string key(len * sizeof(Lab), '\0');
    for (const auto& [ka, ea] : A) {
      for (const auto& [kb, eb] : B) {
        const int z = combine(ea.state, eb.state);
        if (z < 0) continue;
        // labels, closed blocks of b shifted, then renumbered by first
        // appearance
        relabel.assign((size_t)(ea.nclosed + eb.nclosed) + 1, -1);
        relabel[0] = 0;
        int next = 1;
        auto put = [&](size_t pos, Lab l) {
          int& r = relabel[l];
          if (r < 0) r = next++;
          set_label(key, pos, (Lab)r);
        };
        for (size_t i = 0; i < fa; i++) put(i, get_label(ka, i));
        for (size_t i = 0; i < fb; i++) {
          const Lab l = get_label(kb, i);
          put(fa + i, l ? (Lab)(l + ea.nclosed) : (Lab)0);
        }
        for (size_t j = 0; j < src.size(); j++) {
          if (src[j].first == 0) put(fa + fb + j, get_label(ka, (size_t)src[j].second));
          else {
            const Lab l = get_label(kb, (size_t)src[j].second);
            put(fa + fb + j, l ? (Lab)(l + ea.nclosed) : (Lab)0);
          }
        }
        add(M, key, ea.p * eb.p, z, ea.nclosed + eb.nclosed);
        if (++work % 1000000 == 0) check_interrupt();
      }
      if (child_bytes + (double)M.size() * per_entry > max_bytes) { overflow = true; break; }
    }
    n_states = std::max(n_states, (double)M.size());
    if (overflow) break;
    // rescale
    double mx = 0.0;
    for (const auto& kv : M) mx = std::max(mx, kv.second.p);
    double ls = logscale[(size_t)a] + logscale[(size_t)c];
    if (mx > 0.0) {
      for (auto& kv : M) kv.second.p /= mx;
      ls += std::log(mx);
    }
    logscale[(size_t)v] = ls;
    free[(size_t)v] = free[(size_t)a];
    free[(size_t)v].insert(free[(size_t)v].end(), free[(size_t)c].begin(), free[(size_t)c].end());
    spp[(size_t)v] = su;
    std::vector<int>().swap(free[(size_t)a]);
    std::vector<int>().swap(free[(size_t)c]);
    std::vector<int>().swap(spp[(size_t)a]);
    std::vector<int>().swap(spp[(size_t)c]);
  }

  SEXP res = PROTECT(alloc_named_list({"logp", "membership", "overflow", "n_states"}));
  SET_VECTOR_ELT(res, 2, Rf_ScalarLogical(overflow));
  SET_VECTOR_ELT(res, 3, Rf_ScalarReal(n_states));
  if (overflow) {
    SET_VECTOR_ELT(res, 0, Rf_allocVector(REALSXP, 0));
    SET_VECTOR_ELT(res, 1, Rf_allocMatrix(INTSXP, 0, m.n_tips));
    UNPROTECT(1);
    return res;
  }

  // root: the open block becomes a species; renumber blocks by first
  // appearance in tip order
  const std::vector<int>& rfree = free[(size_t)m.root];
  const std::vector<int>& rspp = spp[(size_t)m.root];
  const int n = m.n_tips;
  std::vector<int> pos_of_sp((size_t)m.K, -1);
  for (size_t j = 0; j < rspp.size(); j++) pos_of_sp[(size_t)rspp[j]] = (int)(rfree.size() + j);
  std::unordered_map<std::string, double> fin;
  fin.reserve(maps[(size_t)m.root].size());
  std::vector<int> by_tip((size_t)n);
  for (const auto& [key, en] : maps[(size_t)m.root]) {
    const int open = en.nclosed + 1;   // label of the open block, if any
    for (int t = 0; t < n; t++) {
      if (m.sp[(size_t)t] < 0) continue;
      const Lab l = get_label(key, (size_t)pos_of_sp[(size_t)m.sp[(size_t)t]]);
      by_tip[(size_t)t] = l ? l : open;
    }
    for (size_t i = 0; i < rfree.size(); i++) {
      const Lab l = get_label(key, i);
      by_tip[(size_t)rfree[i]] = l ? l : open;
    }
    relabel.assign((size_t)open + 1, -1);
    std::string fk((size_t)n * sizeof(Lab), '\0');
    int next = 1;
    for (int t = 0; t < n; t++) {
      int& r = relabel[(size_t)by_tip[(size_t)t]];
      if (r < 0) r = next++;
      set_label(fk, (size_t)t, (Lab)r);
    }
    fin[fk] += en.p;
  }
  Map().swap(maps[(size_t)m.root]);

  std::vector<std::pair<const std::string*, double>> parts;
  parts.reserve(fin.size());
  for (const auto& kv : fin) parts.push_back({&kv.first, kv.second});
  std::sort(parts.begin(), parts.end(), [](const auto& x, const auto& y) {
    if (x.second != y.second) return x.second > y.second;
    return *x.first < *y.first;
  });

  const R_xlen_t np = (R_xlen_t)parts.size();
  SEXP logp = PROTECT(Rf_allocVector(REALSXP, np));
  const R_xlen_t nm = (R_xlen_t)std::min<double>((double)np, max_out);
  SEXP memb = PROTECT(Rf_allocMatrix(INTSXP, (int)nm, n));
  double* lp = REAL(logp);
  int* mb = INTEGER(memb);
  const double ls = logscale[(size_t)m.root];
  for (R_xlen_t i = 0; i < np; i++) {
    lp[i] = std::log(parts[(size_t)i].second) + ls;
    if (i >= nm) continue;
    const std::string& k = *parts[(size_t)i].first;
    for (int t = 0; t < n; t++) mb[i + nm * (R_xlen_t)t] = get_label(k, (size_t)t);
  }
  SET_VECTOR_ELT(res, 0, logp);
  SET_VECTOR_ELT(res, 1, memb);
  UNPROTECT(3);
  return res;
}

} // namespace

extern "C" SEXP delineate_loglik_call(SEXP parent, SEXP child, SEXP len, SEXP n_tips, SEXP sp,
                                      SEXP K, SEXP sigma)
{
  return guarded_call([&] { return loglik(parent, child, len, n_tips, sp, K, sigma); });
}

extern "C" SEXP delineate_marginal_call(SEXP parent, SEXP child, SEXP len, SEXP n_tips, SEXP sp,
                                        SEXP K, SEXP sigma)
{
  return guarded_call([&] { return marginal(parent, child, len, n_tips, sp, K, sigma); });
}

extern "C" SEXP delineate_enum_call(SEXP parent, SEXP child, SEXP len, SEXP n_tips, SEXP sp,
                                    SEXP K, SEXP sigma, SEXP max_memory, SEXP max_out)
{
  return guarded_call(
      [&] { return enumerate(parent, child, len, n_tips, sp, K, sigma, max_memory, max_out); });
}
