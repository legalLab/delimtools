/*
 * asap_core.cpp -- ASAP core algorithm, C++ port of asap_core.c / asap_common.c.
 *
 *   Copyright (C) 2015-2016 G Achaz / S Brouillet (original C code)
 *
 *   This program is free software; you can redistribute it and/or
 *   modify it under the terms of the GNU Lesser General Public License
 *   as published by the Free Software Foundation; either version 2.1
 *   of the License, or (at your option) any later version.
 *
 *   This program is distributed in the hope that it will be useful,
 *   but WITHOUT ANY WARRANTY; without even the implied warranty of
 *   MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
 *   GNU Lesser General Public License for more details.
 *
 * Arithmetic (including the float/double mix of the original) and the
 * order in which R's random number generator is consumed are preserved, so
 * results are identical to the C version for the same RNG state.
 */

#include "asap.h"
#include "shared_r.h"

#include <Rmath.h>

#include <cmath>
#include <cstdlib>
#include <cstring>

namespace delimtools {
namespace asap {

namespace {

constexpr double EPSILON = 0.0001;
constexpr int MIN_SUCCESS = 50;

[[noreturn]] void internal_error(int code)
{
  char buf[128];
  std::snprintf(buf, sizeof(buf),
                "ASAP internal error (exit called with code %d). Please report this issue.",
                code);
  throw RError(buf);
}

/* ------------------------------------------------------------ random numbers */

double unirandom()
{
  double u;
  do { u = unif_rand(); } while (u == 0.0 || u >= 1.0);
  return u;
}

double exponentialdev()
{
  double u;
  do { u = unif_rand(); } while (u == 0.0);
  return -std::log(u);
}

double poissondev(double mean) { return (double)Rf_rpois(mean); }

/* ------------------------------------------------------------ data structures */

/* groups of sequences (one per sequence at the start) */
struct Composante {
  int nc = 0;                    /* number of groups */
  std::vector<int> node_compid;  /* group id of each sequence */
  std::vector<int> n_in_comp;    /* size of each group */
  std::vector<std::vector<int>> comp; /* sequence ids of each group */
  std::vector<double> Sall_in_comp;   /* sum of all within-group distances */
  std::vector<int> altered_comp; /* groups altered (merged) this round */
  int naltered = 0;
  std::vector<char> altered;     /* 1 while a group is in altered_comp */
};

/* composition of a group in terms of the groups merged into it */
struct Tabcompo {
  int nb = 0;                    /* nb of groups composing it */
  std::vector<int> effcompo;     /* size of each composing group */
  std::vector<int> nodecompo;    /* id of each composing group */
};

struct Node {
  int anc = -1;
  std::vector<int> desc;
  int round = -1;
  int nbgroups = 0;
  int color = 0;
  double dist = 0;
  double pval = -1;
  double sum_inter = 0;
  double sum_intra = 0;
  double sum_all = 0;
  long nb_inter = 0;
  long nb_intra = 0;
  long nb_all = 0;
  int nbdesc = 0;
  int nb_under = 0;
  char to_draw = 0;
  int first_to_draw = 0;
  char to_be_checked = 1;
  long replicates = 0;
  double S_all_theo = 0.0;
  double S_intra_theo = 0.0;
};

struct LeftRight {
  int R;
  int L;
};

/* distance matrix stored as rows */
struct DistMat {
  long n = 0;
  std::vector<std::vector<double>> dist;
};

/* memset on the first `bytes` bytes of a vector, as the original did */
template <class T>
void memset_bytes(std::vector<T>& v, int value, size_t bytes)
{
  const size_t cap = v.size() * sizeof(T);
  std::memset(v.data(), value, bytes < cap ? bytes : cap);
}

/* ---------------------------------------------------------- comparators */

/* ascending on distance, then on (a, b) */
int compare_case(const void* a, const void* b)
{
  const DistPair* pa = static_cast<const DistPair*>(a);
  const DistPair* pb = static_cast<const DistPair*>(b);
  const double x = pa->d, y = pb->d;
  if (x < y) return -1;
  if (x > y) return 1;
  if (pa->a == pb->a) return pa->b - pb->b;
  return pa->a - pb->a;
}

/* descending on slope (never returns 0, as in the original) */
int compare_parameter(const void* a, const void* b)
{
  const double x = static_cast<const Results*>(a)->other_parameter;
  const double y = static_cast<const Results*>(b)->other_parameter;
  if (x > y) return -1;
  return 1;
}

/* ascending on probability (never returns 0, as in the original) */
int compare_proba(const void* a, const void* b)
{
  const double x = static_cast<const Results*>(a)->proba;
  const double y = static_cast<const Results*>(b)->proba;
  if (x < y) return -1;
  return 1;
}

/* ascending on asap score, ties broken on proba then slope */
int compare_rang(const void* a, const void* b)
{
  const Results* pa = static_cast<const Results*>(a);
  const Results* pb = static_cast<const Results*>(b);
  const double x = pa->score, y = pb->score;
  const double x2 = pa->proba, y2 = pb->proba;
  const double x1 = pa->other_parameter, y1 = pb->other_parameter;
  if (x < y) return -1;
  if (x > y) return 1;
  if (x2 < y2) return -1;
  if (x2 > y2) return 1;
  if (x1 > y1) return -1;
  return 1;
}

/* ---------------------------------------------------------- initialisation */

void initcomp(Composante& comp, int nbseq)
{
  comp.nc = nbseq; /* each sequence starts in its own group */
  comp.node_compid.resize(nbseq);
  comp.n_in_comp.resize(nbseq);
  comp.Sall_in_comp.resize(nbseq);
  comp.comp.assign(nbseq, std::vector<int>(nbseq, -1));
  comp.naltered = 0;
  comp.altered_comp.resize(nbseq);
  comp.altered.resize(nbseq);
  for (int i = 0; i < nbseq; i++) {
    comp.altered_comp[i] = -1;
    comp.comp[i][0] = i;
    comp.n_in_comp[i] = 1;
    comp.Sall_in_comp[i] = 0.0;
    comp.node_compid[i] = i;
    comp.altered[i] = 0;
  }
}

void inittabcompo(std::vector<Tabcompo>& strucompo, int nbseq)
{
  strucompo.resize(nbseq);
  for (int i = 0; i < nbseq; i++) {
    strucompo[i].nb = 1;
    strucompo[i].effcompo.assign(nbseq, 0);
    memset_bytes(strucompo[i].effcompo, -1, (size_t)nbseq);
    strucompo[i].effcompo[0] = 1;
    strucompo[i].nodecompo.assign(nbseq, 0);
    memset_bytes(strucompo[i].nodecompo, -1, (size_t)nbseq);
    strucompo[i].nodecompo[0] = i;
  }
}

void init_nodes(std::vector<Node>& zenodes, long n)
{
  const long nbnodes = (2 * n) - 1;
  zenodes.assign((size_t)nbnodes, Node());
  for (long i = 0; i < nbnodes; i++) {
    zenodes[i].color = (int)((i + 1) % 16);
    zenodes[i].first_to_draw = (int)i;
  }
  for (long i = 0; i < n; i++) {
    zenodes[i].color = (int)(i % 16);
    zenodes[i].nb_under = 1;
  }
}

/* sorted list of all pairwise distances */
std::vector<DistPair> mattolist(const DistMat& d)
{
  const size_t npairs = (size_t)(d.n * (d.n - 1) / 2);
  std::vector<DistPair> list(npairs, DistPair{0, 0, 0.0, 0});
  size_t k = 0;
  for (long i = 0; i < d.n - 1; i++)
    for (long j = i + 1; j < d.n; j++) {
      list[k].a = (int)i;
      list[k].b = (int)j;
      list[k].d = d.dist[i][j];
      list[k].g = -1;
      k++;
    }
  std::qsort(list.data(), k, sizeof(DistPair), compare_case);
  return list;
}

/* reset all groups altered in the last round */
void clearalltab(std::vector<Tabcompo>& strucompo, Composante& comp, int nbseq)
{
  for (int j = 0; j < comp.naltered; j++) {
    const int i = comp.altered_comp[j];
    if (i == -1) internal_error(1);
    strucompo[i].nb = comp.n_in_comp[i];
    memset_bytes(strucompo[i].effcompo, -1, (size_t)nbseq);
    strucompo[i].effcompo[0] = comp.n_in_comp[i];
    strucompo[i].nb = 1;
    comp.altered[i] = 0;
  }
  memset_bytes(comp.altered_comp, -1, (size_t)comp.naltered);
  memset_bytes(comp.altered, 0, (size_t)nbseq);
  comp.naltered = 0;
}

/* ---------------------------------------------------------- clustering */

/* merge the group of sequence b into the group of sequence a */
int agglutine(int a, int b, Composante& compo, const DistMat& mat, long* nbinter,
              double* Sinter, std::vector<Tabcompo>& strucompo)
{
  int aa = compo.node_compid[a];
  int bb = compo.node_compid[b];
  const int nbnewcomp = compo.n_in_comp[aa] + compo.n_in_comp[bb];

  if (aa == bb) return 0;

  if (bb < aa) { /* keep the smallest index after grouping */
    int temp = bb; bb = aa; aa = temp;
    temp = b; b = a; a = temp;
  }

  compo.Sall_in_comp[aa] += compo.Sall_in_comp[bb];

  for (int i = 0; i < compo.n_in_comp[aa]; i++)
    for (int j = 0; j < compo.n_in_comp[bb]; j++) {
      (*Sinter) += mat.dist[compo.comp[aa][i]][compo.comp[bb][j]];
      (*nbinter)++;
      compo.Sall_in_comp[aa] += mat.dist[compo.comp[aa][i]][compo.comp[bb][j]];
    }

  for (int k = compo.n_in_comp[aa], j = 0; k < nbnewcomp; k++, j++) {
    compo.comp[aa][k] = compo.comp[bb][j];
    compo.node_compid[compo.comp[bb][j]] = aa;
    compo.comp[bb][j] = -1;
  }

  if (compo.altered[aa] == 0) {
    compo.altered_comp[compo.naltered] = aa;
    compo.naltered++;
    compo.altered[aa] = 1;
  }

  if (compo.altered[bb] == 1) { /* bb was modified this round: drop it */
    for (int i = 0; i < compo.naltered; i++)
      if (compo.altered_comp[i] == bb) {
        for (int j = i; j < compo.naltered - 1; j++)
          compo.altered_comp[j] = compo.altered_comp[j + 1];
        break;
      }
    compo.naltered--;
  }

  for (int i = strucompo[aa].nb, j = 0; i < strucompo[aa].nb + strucompo[bb].nb; i++, j++) {
    strucompo[aa].effcompo[i] = strucompo[bb].effcompo[j];
    strucompo[aa].nodecompo[i] = strucompo[bb].nodecompo[j];
  }
  strucompo[aa].nb = strucompo[aa].nb + strucompo[bb].nb;

  strucompo[bb].nb = 0;
  memset_bytes(strucompo[bb].effcompo, 0, (size_t)mat.n);
  memset_bytes(strucompo[bb].nodecompo, 0, (size_t)mat.n);
  compo.altered[bb] = 0;

  compo.nc = compo.nc - 1;
  compo.n_in_comp[aa] = nbnewcomp;
  compo.n_in_comp[bb] = 0;
  return 1;
}

long sommeprodtab(const std::vector<int>& t, int nb)
{
  long s = 0;
  for (int i = 0; i < nb - 1; i++)
    for (int j = i + 1; j < nb; j++) s += (t[i] * t[j]);
  return s;
}

/* turn every group altered this round into a new tree node */
void from_compo_to_tree(Composante& comp, std::vector<Node>& zenodes, int* node_ori,
                        std::vector<int>& list_nodes, const DistMat& mat,
                        std::vector<Tabcompo>& strucompo, int r, double dist, int nbgr)
{
  const int maxnodes = (int)((2 * mat.n) - 1);

  for (int i = 0; i < comp.naltered; i++) {
    const int c1 = comp.altered_comp[i];
    const int l = comp.n_in_comp[c1];

    if (l <= 1) internal_error(1); /* "comp to tree: this should never happen" */

    int nleaves = 0;
    double sum_all, sum_intra, sum_inter;
    long nb_all, nb_inter;

    (*node_ori)++;
    if (*node_ori >= maxnodes) internal_error(1);

    const int nbstruct = strucompo[c1].nb;
    Node& nn = zenodes[*node_ori];
    nn.nbdesc = nbstruct;
    nn.desc.assign((size_t)nbstruct, 0);
    nn.color = (*node_ori) % 16;
    nn.round = r;
    nn.dist = dist;
    nn.nbgroups = nbgr;

    for (int j = 0; j < nbstruct; j++) {
      const int olnod = list_nodes[strucompo[c1].nodecompo[j]];
      nn.desc[j] = olnod;
      if (olnod < 0 || olnod >= maxnodes) internal_error(1);
      nleaves += zenodes[olnod].nb_under;
      zenodes[olnod].anc = *node_ori;
    }
    nn.nb_under = nleaves;

    /* all sequences of the merged groups now hang under the new node */
    for (int j = 0; j < nbstruct; j++) {
      const int olnod = strucompo[c1].nodecompo[j];
      if (olnod < 0 || olnod >= maxnodes) internal_error(1);
      for (int k = 0; k < comp.n_in_comp[olnod]; k++)
        list_nodes[comp.comp[olnod][k]] = *node_ori;
    }

    sum_all = comp.Sall_in_comp[c1];
    nb_all = (l * (l - 1)) / 2;

    sum_intra = 0;
    for (int j = 0; j < nn.nbdesc; j++)
      sum_intra = sum_intra + zenodes[nn.desc[j]].sum_all;

    sum_inter = sum_all - sum_intra;
    nb_inter = sommeprodtab(strucompo[c1].effcompo, strucompo[c1].nb);

    nn.sum_all = sum_all;
    nn.nb_all = nb_all;
    nn.nb_inter = nb_inter;
    nn.sum_inter = sum_inter;
    nn.nb_intra = nb_all - nb_inter;
    nn.sum_intra = sum_all - sum_inter;
  }
}

/* steepness of the distance curve around d */
double calcul_pente(double d, const DistPair* ListDist, int nbv, float pond_pente)
{
  int shift_r_H = 0, shift_r_L = 0;
  double d_min, d_max, d_L, d_H;
  int i = 0;

  while (i < nbv - 1 && ListDist[i].d != d) i++; /* first value of distance d */

  d_min = ListDist[i].d * (1.0 + pond_pente);
  d_max = (i > 0) ? ListDist[i - 1].d * (1.0 - pond_pente) : ListDist[i].d * (1.0 - pond_pente);

  while (i + shift_r_H < nbv && ListDist[i + shift_r_H].d <= d_min) shift_r_H++;
  /* When every larger distance is within d_min the window runs off the end
     of the list; the upper bound is then the largest distance.  (The
     original read ListDist[nbv], one element past the end.) */
  d_H = ListDist[(i + shift_r_H < nbv) ? i + shift_r_H : nbv - 1].d;

  while ((i - shift_r_L) > 0 && ListDist[i - shift_r_L].d >= d_max) shift_r_L++;
  d_L = ListDist[i - shift_r_L].d;

  if (shift_r_H + shift_r_L)
    return (d_H - d_L) / (double)((1.0 + d_H + d_L) * (shift_r_H + shift_r_L));
  return 0;
}

/* ---------------------------------------------------------- coalescent simulation */

void split_size(LeftRight* size, int tot, int* min, int* max)
{
  int U1, U2, i;
  int c = 0;
  char side = 0;

  U1 = (int)std::floor(unirandom() * tot) + 1; /* an int in [1,tot] */
  c = 0;
  for (i = *min; i <= *max; i++) {
    c += size[i].L * i;
    if (c >= U1) { side = 'l'; break; }
    c += size[i].R * i;
    if (c >= U1) { side = 'r'; break; }
  }

  U2 = (int)std::floor(unirandom() * i) + 1; /* an int in [1,i] */

  if (side == 'r') {
    size[i].R--;
    size[U2 - 1].R++;
    size[(i + 1) - U2 - 1].R++;
  } else {
    size[i].L--;
    size[U2 - 1].L++;
    size[(i + 1) - U2 - 1].L++;
  }

  *min = (U2 - 1 < *min) ? U2 - 1 : *min;
  *min = ((i + 1) - U2 - 1 < *min) ? (i + 1) - U2 - 1 : *min;

  while (size[*max].L == 0 && size[*max].R == 0) (*max)--;
}

void compute_length(double t, const LeftRight* size, double* lengthTreeLeft,
                    double* lengthTreeRight, int min, int max)
{
  for (int i = min; i <= max; i++) {
    lengthTreeLeft[i] += (size[i].L * t);
    lengthTreeRight[i] += (size[i].R * t);
  }
}

int random_pi(int n, double MutRate, double* lengthTreeLeft, double* lengthTreeRight,
              LeftRight* size, double* S_intra, long* n_intra, double* S_all, int k_obs)
{
  int i, min, max;
  double t;
  int k = k_obs;
  int m;

  size[k - 1].L = 1;
  size[n - k - 1].R = 1;
  if (k > n - k) { max = k - 1; min = n - k - 1; }
  else { min = k - 1; max = n - k - 1; }

  t = exponentialdev();
  compute_length(t, size, lengthTreeLeft, lengthTreeRight, min, max);

  for (i = 3; i <= n; i++) {
    split_size(size, n - i + 1, &min, &max);
    t = (exponentialdev() * (2.0 / ((double)i * (i - 1.0))));
    compute_length(t, size, lengthTreeLeft, lengthTreeRight, min, max);
  }

  *S_intra = 0;
  *S_all = 0;

  for (i = 0; i <= k; i++) {
    m = (int)poissondev(MutRate * lengthTreeLeft[i]);
    *S_intra += m * (i + 1.0) * (k - i - 1);
    *S_all += m * (i + 1.0) * (n - i - 1.0);
  }
  for (i = 0; i <= n - k; i++) {
    m = (int)poissondev(MutRate * lengthTreeRight[i]);
    *S_intra += m * (i + 1.0) * (n - k - i - 1);
    *S_all += m * (i + 1.0) * (n - i - 1.0);
  }

  *n_intra = (long)((k * (k - 1.0) / 2.0) + ((n - k) * (n - k - 1.0) / 2.0));

  std::memset(lengthTreeLeft, 0, (size_t)k * sizeof(double));
  std::memset(lengthTreeRight, 0, (size_t)(n - k) * sizeof(double));
  size[0].L = 0;
  size[0].R = 0;
  return k;
}

struct SimBuffers {
  std::vector<LeftRight> size;
  std::vector<double> lengthTreeLeft;
  std::vector<double> lengthTreeRight;
};

void new_stat_coal(std::vector<Node>& zenodes, int lenSeq, Composante& comp,
                   double pi_inter_obs, double pi_intra_obs, int part, SimBuffers& buf,
                   std::vector<Results>& scores, const std::vector<int>& list_node,
                   double S_intra_tot_obs, long nb_intra_tot_obs)
{
  int i, k, j, c1;
  int current_node, nleaves;
  const int nbreplicates_ini = 500;
  const int effort = (int)1e5;
  int nb_skipped = 0;
  int replicates;
  double S_intra_altered_obs = 0;
  double S_intra_theo = 0, S_all_theo = 0;
  double pi_intra_theo = 0;
  double S_intra_theo_partition = 0;
  double pi_intra_theo_partition;
  long nb_intra_theo;
  long nb_intra_theo_partition;
  long nb_intra_altered = 0;
  double theta;
  long part_replicates = 0;
  double pi_inter_node;

  /* retrieve info on altered nodes */
  scores[part].proba = 0;
  for (i = 0; i < comp.naltered; i++) {
    c1 = comp.altered_comp[i];
    current_node = list_node[comp.comp[c1][0]];
    nb_intra_altered += zenodes[current_node].nb_intra;
    S_intra_altered_obs += zenodes[current_node].sum_intra;

    if (zenodes[current_node].nb_intra == 0) { /* all descendants are leaves */
      zenodes[current_node].pval = 1;
      zenodes[current_node].to_draw = 0;
    } else {
      zenodes[current_node].to_draw = 1;
      zenodes[current_node].pval = 0;
    }
  }

  if (part == 0) {
    scores[part].proba = 1;
    return;
  }

  /* compare with simulations */
  replicates = nbreplicates_ini;
  nb_skipped = 0;

  for (k = 0; k < replicates; k++) {
    S_intra_theo_partition = 0;
    nb_intra_theo_partition = 0;

    for (i = 0; i < comp.naltered; i++) {
      int k_obs = 0;
      c1 = comp.altered_comp[i];
      if (comp.comp[c1][0] == -1) internal_error(1);

      current_node = list_node[comp.comp[c1][0]];
      Node& cn = zenodes[current_node];

      pi_inter_node = (cn.nb_inter > 0) ? cn.sum_inter / cn.nb_inter : 0;
      const double pi_intra_node = (cn.nb_intra > 0) ? cn.sum_intra / cn.nb_intra : 0;

      nleaves = cn.nb_under;
      for (j = 0; j < cn.nbdesc; j++) {
        const int d = cn.desc[j];
        if (zenodes[d].nb_under > k_obs) k_obs = zenodes[d].nb_under;
      }

      if (cn.to_be_checked == 0) continue;

      /* coalescent simulation with a theta matching the observed inter */
      theta = lenSeq * pi_inter_node * nleaves / (2.0 * (nleaves - 1.0));

      random_pi(nleaves, theta / 2.0, buf.lengthTreeLeft.data(), buf.lengthTreeRight.data(),
                buf.size.data(), &S_intra_theo, &nb_intra_theo, &S_all_theo, k_obs);

      pi_intra_theo = (nb_intra_theo == 0) ? 0 : S_intra_theo / (double)nb_intra_theo;

      if (cn.nb_intra > 0 && pi_intra_theo - EPSILON <= pi_intra_node * lenSeq) cn.pval++;

      cn.S_all_theo += S_all_theo;
      cn.S_intra_theo += S_intra_theo;

      nb_intra_theo_partition += nb_intra_theo;
      S_intra_theo_partition += S_intra_theo;

      /* once the partition p-value is good enough, start dropping nodes */
      if (k > nbreplicates_ini - 1 && scores[part].proba >= MIN_SUCCESS) {
        if (cn.pval >= MIN_SUCCESS) {
          nb_skipped++;
          cn.to_be_checked = 0;
          cn.replicates = (k + 1);
          cn.pval = (cn.pval + 1) / ((k + 1) + 1.0);
          if ((cn.pval + 1.0) > (k + 1) + 1.0) {
            r_warnf("PB pval:%f k: %d curent_node:%d ", cn.pval, k, current_node);
            internal_error(54);
          }
        }
      }
    }

    /* partition statistics while all nodes are still computed */
    if (nb_skipped == 0) {
      S_intra_theo_partition += (S_intra_tot_obs - S_intra_altered_obs) * lenSeq;
      nb_intra_theo_partition += nb_intra_tot_obs - nb_intra_altered;
      pi_intra_theo_partition = S_intra_theo_partition / (double)nb_intra_theo_partition;
      part_replicates = k + 1;
      if (pi_intra_theo_partition - EPSILON <= (pi_intra_obs * lenSeq)) scores[part].proba++;
    }

    if (nb_skipped < comp.naltered) {
      replicates *= 2;
      if (replicates > effort) replicates = effort;
    }
  }

  for (i = 0; i < comp.naltered; i++) {
    c1 = comp.altered_comp[i];
    current_node = list_node[comp.comp[c1][0]];
    if (zenodes[current_node].to_be_checked == 1 && zenodes[current_node].nb_intra > 0)
      zenodes[current_node].pval = (zenodes[current_node].pval + 1.0) / (k + 1.0);
  }

  scores[part].proba = (scores[part].proba + 1) / (double)(part_replicates + 1);
  if (scores[part].proba > 1 || scores[part].proba < 0)
    r_warnf("PB %d %f\n", part, scores[part].proba);
  scores[part].intra = pi_intra_obs;
  scores[part].inter = pi_inter_obs;
}

/* number of child nodes with a p-value <= score, recursively */
int specie_node_recurse(const std::vector<Node>& zenodes, int n, double score)
{
  if (zenodes[n].nbdesc > 0 && zenodes[n].pval <= score) {
    int nb = 0;
    for (int i = 0; i < zenodes[n].nbdesc; i++)
      nb += specie_node_recurse(zenodes, zenodes[n].desc[i], score);
    return nb;
  }
  return 1;
}

int compo_rspecie(const Composante& comp, const std::vector<Node>& zenodes, double seuil,
                  const std::vector<int>& list_node, int nbseq, std::vector<Results>& scores,
                  int round)
{
  int nb_rplus = 0;
  scores[round].nb_nodes = 0;
  for (int i = 0; i < nbseq; i++) {
    if (comp.n_in_comp[i] != 0) {
      const int current_node = list_node[comp.comp[i][0]];
      if (zenodes[current_node].dist == scores[round].d) {
        for (int k = 0; k < zenodes[current_node].nbdesc; k++)
          nb_rplus += specie_node_recurse(zenodes, zenodes[current_node].desc[k], seuil);
      } else {
        nb_rplus += specie_node_recurse(zenodes, current_node, seuil);
      }
      scores[round].nb_nodes++;
    }
  }
  return nb_rplus;
}

} // namespace

/* ------------------------------------------------------------------ driver */

std::vector<Results> run_asap(const double* dv, int n, const Parameter& asap_param)
{
  DistMat mat;
  mat.n = n;
  mat.dist.assign((size_t)n, std::vector<double>((size_t)n, 0.0));
  for (int i = 0; i < n; i++)
    for (int j = 0; j < i; j++) {
      const double d = dv[(long)i * (i - 1) / 2 + j];
      mat.dist[i][j] = d;
      mat.dist[j][i] = d;
    }

  const std::vector<DistPair> ListDist = mattolist(mat);

  Composante comp;
  initcomp(comp, n);
  std::vector<Tabcompo> strucompo;
  inittabcompo(strucompo, n);
  std::vector<Node> zenodes;
  init_nodes(zenodes, n);

  std::vector<int> list_node((size_t)n);
  for (int i = 0; i < n; i++) list_node[i] = i;
  int lastnode = n - 1;

  std::vector<Results> scores((size_t)(n > 0 ? n : 0) + 1, Results());

  const int nbnodesmax = (int)((2 * mat.n) - 1);
  SimBuffers buf;
  buf.lengthTreeLeft.assign((size_t)nbnodesmax, 0.0);
  buf.lengthTreeRight.assign((size_t)nbnodesmax, 0.0);
  buf.size.assign((size_t)nbnodesmax, LeftRight{0, 0});

  int i = 0, nbresults = 0, test = 0;
  float pi_inter = 0, pi_intra = 0;
  double S_inter = 0, S_intra = 0, dist, S_all = 0;
  long nbinter = 0, nbintra = 0, n_all = 0;
  int nbspecies_rec = 0;

  while (i < asap_param.nbpairs && comp.nc >= 1) {
    dist = ListDist[i].d;
    test = 0;

    /* group all sequences at this distance */
    while (i < asap_param.nbpairs && dist == ListDist[i].d) {
      test += agglutine(ListDist[i].a, ListDist[i].b, comp, mat, &nbinter, &S_inter, strucompo);
      i++;
    }

    if (test) {
      if ((size_t)nbresults >= scores.size()) scores.resize(scores.size() + (size_t)n);
      Results& sc = scores[nbresults];
      sc.d = dist;
      sc.d_jump = (dist + ((nbresults) ? scores[nbresults - 1].d : 0)) / 2.0;
      sc.nbgroups = comp.nc;
      sc.rank = i;

      from_compo_to_tree(comp, zenodes, &lastnode, list_node, mat, strucompo, nbresults, dist,
                         comp.nc);
      sc.last_node = lastnode;

      if (comp.naltered == 0) internal_error(1);

      if (nbintra != 0) pi_intra = (float)(S_intra) / (float)nbintra;
      else pi_intra = 0;
      if (nbinter != 0) pi_inter = (float)(S_inter) / (float)nbinter;
      else pi_inter = 0;

      S_all = S_intra + S_inter;
      n_all = nbintra + nbinter;

      new_stat_coal(zenodes, asap_param.lenSeq, comp, pi_inter, pi_intra, nbresults, buf,
                    scores, list_node, S_intra, nbintra);

      const int nbspecies = (nbresults == 0) ? n : scores[nbresults - 1].nbgroups;
      nbspecies_rec = compo_rspecie(comp, zenodes, asap_param.seuil_pvalue, list_node, n,
                                    scores, nbresults);
      if (nbspecies_rec < nbspecies) nbspecies_rec = nbspecies;

      scores[nbresults].nbspecRec = nbspecies_rec;
      scores[nbresults].nbspec = nbspecies;
      scores[nbresults].other_parameter =
          calcul_pente(dist, ListDist.data(), asap_param.nbpairs, asap_param.pond_pente);

      nbresults++;
    }

    S_intra = S_all;
    nbintra = n_all;
    S_inter = 0;
    nbinter = 0;

    clearalltab(strucompo, comp, n);
  }

  scores.resize((size_t)nbresults);
  return scores;
}

void rank_partitions(std::vector<Results>& scores, double pond_score)
{
  const size_t nb = scores.size();
  if (nb == 0) return;

  std::qsort(scores.data(), nb, sizeof(Results), compare_proba);
  for (size_t i = 0; i < nb; i++) scores[i].rank_proba = (int)i + 1;

  std::qsort(scores.data(), nb, sizeof(Results), compare_parameter);
  for (size_t i = 0; i < nb; i++) scores[i].rank_pente = (int)i + 1;

  for (size_t i = 0; i < nb; i++)
    scores[i].score = scores[i].rank_pente * (1.0 - pond_score) + scores[i].rank_proba * pond_score;

  std::qsort(scores.data(), nb, sizeof(Results), compare_rang);
  for (size_t i = 0; i < nb; i++) scores[i].rank_general = (int)i + 1;
}

} // namespace asap
} // namespace delimtools
