/*
 * shared_seqbits.h -- bit-parallel site counting, shared by the ABGD
 * distance models (abgd_core.cpp) and the distance call used by the other
 * methods (dist_r.cpp).
 *
 * Every sequence is encoded once into 64-site words.  Each word holds one
 * bit-plane per symbol class (bit i of a plane is set when site i belongs to
 * that class), so the per-site rules of the distance models become a few
 * bitwise operations and popcounts per 64 sites.  The counts are exactly
 * the integers the per-site loops of the original code produce; the
 * per-site rules each function reproduces are stated next to it.
 *
 * Input symbols are the upper-case alphabet accepted by the FASTA reader:
 * A C G T, the IUPAC codes R Y M K S W V H D B, N, '-', '+' and Z.
 *
 * This header has no R dependency, so it can be tested on its own.
 */
#ifndef DELIMTOOLS_SHARED_SEQBITS_H
#define DELIMTOOLS_SHARED_SEQBITS_H

#include <cstddef>
#include <cstdint>
#include <stdexcept>
#include <string>
#include <vector>

namespace delimtools {

/* number of set bits (the portable branch can be forced with
   -DDELIMTOOLS_PORTABLE_POPCOUNT for testing) */
inline int popcount64(std::uint64_t x)
{
#if (defined(__GNUC__) || defined(__clang__)) && !defined(DELIMTOOLS_PORTABLE_POPCOUNT)
  return __builtin_popcountll(x);
#else
  x = x - ((x >> 1) & 0x5555555555555555ULL);
  x = (x & 0x3333333333333333ULL) + ((x >> 2) & 0x3333333333333333ULL);
  x = (x + (x >> 4)) & 0x0F0F0F0F0F0F0F0FULL;
  return (int)((x * 0x0101010101010101ULL) >> 56);
#endif
}

/* The 12 bit-planes of one 64-site word. */
enum Plane {
  P_A, P_C, P_G, P_T,     /* site may be this base (set for IUPAC codes too) */
  P_UA, P_UC, P_UG, P_UT, /* site is exactly this, unambiguous, base */
  P_GAP,                  /* '-' */
  P_PLUS,                 /* '+' (recoded indel) */
  P_N,                    /* 'N' */
  P_Z,                    /* 'Z' */
  N_PLANES
};

/* plane membership of one symbol, as a bit set over Plane */
inline unsigned symbol_planes(char c)
{
  constexpr unsigned A = 1u << P_A, C = 1u << P_C, G = 1u << P_G, T = 1u << P_T;
  switch (c) {
  case 'A': return A | (1u << P_UA);
  case 'C': return C | (1u << P_UC);
  case 'G': return G | (1u << P_UG);
  case 'T': return T | (1u << P_UT);
  case 'R': return A | G;
  case 'Y': return C | T;
  case 'M': return A | C;
  case 'K': return G | T;
  case 'S': return C | G;
  case 'W': return A | T;
  case 'V': return A | C | G;
  case 'H': return A | C | T;
  case 'D': return A | G | T;
  case 'B': return C | G | T;
  case 'N': return 1u << P_N;
  case '-': return 1u << P_GAP;
  case '+': return 1u << P_PLUS;
  case 'Z': return 1u << P_Z;
  default:
    throw std::invalid_argument(std::string("unexpected symbol '") + c + "' in alignment");
  }
}

class SeqBits {
public:
  /* all sequences must have exactly `len` sites (checked by the caller) */
  SeqBits(const std::vector<const std::string*>& seqs, long len)
      : nseq_(seqs.size()), len_(len), nwords_((size_t)((len + 63) / 64)),
        bits_(nseq_ * nwords_ * N_PLANES, 0)
  {
    for (size_t s = 0; s < nseq_; ++s) {
      const std::string& seq = *seqs[s];
      for (long i = 0; i < len_; ++i) {
        const unsigned planes = symbol_planes(seq[(size_t)i]);
        std::uint64_t* w = word(s, (size_t)i / 64);
        const std::uint64_t bit = std::uint64_t(1) << (i % 64);
        for (int p = 0; p < N_PLANES; ++p)
          if (planes & (1u << p)) w[p] |= bit;
      }
    }
  }

  long length() const { return len_; }

  /*
   * Sites where compare_dna(x, y) == 0, i.e. counted as a difference:
   *   - either symbol is '-' or '+': a difference only for '-' against '+';
   *   - otherwise, either is N: never a difference;
   *   - otherwise, either is Z: a difference only against A, C, G or T;
   *   - otherwise: a difference when the base sets do not overlap
   *     (A/C/G/T among themselves, an unambiguous base outside an IUPAC
   *     code, or the complementary pairs M/K, R/Y, W/S).
   * The padding bits after the last site have every plane clear; the
   * overlap rule would count them, so the result is masked to real sites.
   */
  static std::uint64_t diff_mask(const std::uint64_t* x, const std::uint64_t* y,
                                 std::uint64_t valid)
  {
    const std::uint64_t indel = x[P_GAP] | x[P_PLUS] | y[P_GAP] | y[P_PLUS];
    const std::uint64_t indel_diff = (x[P_GAP] & y[P_PLUS]) | (x[P_PLUS] & y[P_GAP]);
    const std::uint64_t ux = x[P_UA] | x[P_UC] | x[P_UG] | x[P_UT];
    const std::uint64_t uy = y[P_UA] | y[P_UC] | y[P_UG] | y[P_UT];
    const std::uint64_t z = x[P_Z] | y[P_Z];
    const std::uint64_t z_diff = (x[P_Z] & uy) | (ux & y[P_Z]);
    const std::uint64_t overlap =
        (x[P_A] & y[P_A]) | (x[P_C] & y[P_C]) | (x[P_G] & y[P_G]) | (x[P_T] & y[P_T]);
    const std::uint64_t rest = ~(indel | x[P_N] | y[P_N]);
    return (indel_diff | (rest & (z_diff | (~overlap & ~z)))) & valid;
  }

  /* simple and JC69 models */
  struct DiffCounts {
    long diff = 0;      /* compare_dna(x, y) == 0 */
    long gap_or_n = 0;  /* x or y is '-' or 'N' */
    long gap = 0;       /* x or y is '-' (check_compat() counts these) */
  };
  DiffCounts diff_counts(size_t a, size_t b) const
  {
    DiffCounts r;
    for (size_t w = 0; w < nwords_; ++w) {
      const std::uint64_t* x = word(a, w);
      const std::uint64_t* y = word(b, w);
      const std::uint64_t gap = x[P_GAP] | y[P_GAP];
      r.diff += popcount64(diff_mask(x, y, valid(w)));
      r.gap_or_n += popcount64(gap | x[P_N] | y[P_N]);
      r.gap += popcount64(gap);
    }
    return r;
  }

  /* sites where one sequence has '-' and the other a base (A/C/G/T or an
     IUPAC code): the extra differences when gaps are a fifth state (used by
     dist_r.cpp, not by the ABGD models) */
  long gap_base_count(size_t a, size_t b) const
  {
    long r = 0;
    for (size_t w = 0; w < nwords_; ++w) {
      const std::uint64_t* x = word(a, w);
      const std::uint64_t* y = word(b, w);
      const std::uint64_t bx = x[P_A] | x[P_C] | x[P_G] | x[P_T];
      const std::uint64_t by = y[P_A] | y[P_C] | y[P_G] | y[P_T];
      r += popcount64((x[P_GAP] & by) | (bx & y[P_GAP]));
    }
    return r;
  }

  /*
   * K80 model.  Among the differences, a site is a transition when x is an
   * unambiguous base and y may be its transition partner (is_transition():
   * T with C/S/M/V, C with T/W/K/D, A with G/S/K/B, G with A/W/M/H); every
   * other difference is a transversion.
   */
  struct K80Counts {
    long tsi = 0;  /* transitions */
    long tsv = 0;  /* transversions */
    long gap = 0;  /* x or y is '-' */
  };
  K80Counts k80_counts(size_t a, size_t b) const
  {
    K80Counts r;
    long diff = 0;
    for (size_t w = 0; w < nwords_; ++w) {
      const std::uint64_t* x = word(a, w);
      const std::uint64_t* y = word(b, w);
      const std::uint64_t d = diff_mask(x, y, valid(w));
      const std::uint64_t ts = (x[P_UT] & y[P_C]) | (x[P_UC] & y[P_T]) |
                               (x[P_UA] & y[P_G]) | (x[P_UG] & y[P_A]);
      diff += popcount64(d);
      r.tsi += popcount64(d & ts);
      r.gap += popcount64(x[P_GAP] | y[P_GAP]);
    }
    r.tsv = diff - r.tsi;
    return r;
  }

  /* TN93 model: only sites where both bases are unambiguous */
  struct TN93Counts {
    long nsites = 0;            /* both unambiguous */
    long ag = 0, ct = 0;        /* A<->G and C<->T transitions */
    long tv = 0;                /* transversions */
    long base[4] = {0, 0, 0, 0}; /* A, C, G, T over both sequences */
    long gap = 0;               /* x or y is '-' */
  };
  TN93Counts tn93_counts(size_t a, size_t b) const
  {
    TN93Counts r;
    long same = 0;
    for (size_t w = 0; w < nwords_; ++w) {
      const std::uint64_t* x = word(a, w);
      const std::uint64_t* y = word(b, w);
      const std::uint64_t v = (x[P_UA] | x[P_UC] | x[P_UG] | x[P_UT]) &
                              (y[P_UA] | y[P_UC] | y[P_UG] | y[P_UT]);
      r.nsites += popcount64(v);
      for (int k = 0; k < 4; ++k)
        r.base[k] += popcount64(x[P_UA + k] & v) + popcount64(y[P_UA + k] & v);
      r.ag += popcount64((x[P_UA] & y[P_UG]) | (x[P_UG] & y[P_UA]));
      r.ct += popcount64((x[P_UC] & y[P_UT]) | (x[P_UT] & y[P_UC]));
      same += popcount64((x[P_UA] & y[P_UA]) | (x[P_UC] & y[P_UC]) | (x[P_UG] & y[P_UG]) |
                         (x[P_UT] & y[P_UT]));
      r.gap += popcount64(x[P_GAP] | y[P_GAP]);
    }
    r.tv = r.nsites - same - r.ag - r.ct;
    return r;
  }

private:
  const std::uint64_t* word(size_t s, size_t w) const
  {
    return &bits_[(s * nwords_ + w) * N_PLANES];
  }
  std::uint64_t* word(size_t s, size_t w) { return &bits_[(s * nwords_ + w) * N_PLANES]; }

  /* mask of the real sites in word w */
  std::uint64_t valid(size_t w) const
  {
    const long rem = len_ - (long)w * 64;
    return rem >= 64 ? ~std::uint64_t(0) : ((std::uint64_t(1) << rem) - 1);
  }

  size_t nseq_;
  long len_;
  size_t nwords_;
  std::vector<std::uint64_t> bits_; /* [sequence][word][plane] */
};

} // namespace delimtools

#endif
