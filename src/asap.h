/*
 * asap.h -- ASAP (Assemble Species by Automatic Partitioning), C++ port.
 *
 * Original C implementation (asap_core.c, asap_common.c):
 *   Copyright (C) 2015-2016 G Achaz / S Brouillet, GNU LGPL 2.1 or later.
 *   Puillandre N, Brouillet S, Achaz G (2021) Mol. Ecol. Resour. 21:609.
 *
 * Only the parts reachable from the R interface are ported: hierarchical
 * clustering of the sorted pairwise distances, the coalescent-simulation
 * p-values of every partition and the slope ("barcode gap") statistic.
 * The web/graphical/Spart output code of the original is not included.
 */
#ifndef DELIMTOOLS_ASAP_H
#define DELIMTOOLS_ASAP_H

#include <vector>

namespace delimtools {
namespace asap {

/* one pairwise distance (kept trivially copyable: sorted with qsort) */
struct DistPair {
  int a;      /* id of seq 1 */
  int b;      /* id of seq 2 */
  double d;   /* distance between a and b */
  int g;
};

/* one partition (kept trivially copyable: sorted with qsort) */
struct Results {
  int nbgroups;
  int nbspec;
  int nbspecRec;
  int last_node;
  double proba;
  double d;
  double d_jump;
  int rank;
  int rank_pente;     /* rank for slope */
  int rank_proba;     /* rank for proba */
  int rank_general;   /* rank for asap score */
  int nb_nodes;
  double inter;
  double intra;
  double other_parameter; /* slope */
  double score;           /* asap score */
};

struct Parameter {
  int lenSeq;
  int nbpairs;
  int replicates;
  float seuil_pvalue;
  float pond_score;
  float pond_pente;
};

/* Lower-triangular distance vector (i > j, offset i*(i-1)/2 + j) -> partitions,
 * one per distance at which groups were merged, in clustering order. */
std::vector<Results> run_asap(const double* lower_tri, int n, const Parameter& param);

/* Rank partitions and compute the ASAP score exactly like the original main(). */
void rank_partitions(std::vector<Results>& scores, double pond_score);

} // namespace asap
} // namespace delimtools

#endif
