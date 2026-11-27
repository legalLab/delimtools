/*
 * shared_dna.h -- nucleotide comparison shared by the ABGD and ASAP engines.
 *
 * compare_dna() is G. Achaz's compare_DNA() (abgdCore.c / ASAP oldfns.c),
 * which both programs carried as identical private copies.  ASAP calls it
 * site by site; ABGD uses the bit-parallel equivalent in shared_seqbits.h,
 * which gives the same answer for every pair of symbols.
 *   Copyright (C) 2008-2013 G Achaz -- GNU LGPL 2.1 or later.
 *
 * Returns 1 when the two (upper-case) IUPAC symbols can denote the same base
 * (i.e. they are NOT counted as a difference), 0 otherwise.
 */
#ifndef DELIMTOOLS_SHARED_DNA_H
#define DELIMTOOLS_SHARED_DNA_H

namespace delimtools {

inline short compare_dna(char s1, char s2)
{
  /* standard DNA */
  if ((s1 == 'A' || s1 == 'C' || s1 == 'G' || s1 == 'T') &&
      (s2 == 'A' || s2 == 'C' || s2 == 'G' || s2 == 'T'))
    return (s1 == s2) ? 1 : 0;

  /* deletions: only a difference if the alignment has been recoded */
  if (s1 == '-' || s2 == '-' || s1 == '+' || s2 == '+') {
    if ((s1 == '-' && s2 == '+') || (s2 == '-' && s1 == '+')) return 0;
    return 1;
  }

  if (s1 == 'N' || s2 == 'N') return 1;

  if (s1 == 'A') return (s2=='M'||s2=='R'||s2=='W'||s2=='V'||s2=='H'||s2=='D') ? 1 : 0;
  if (s2 == 'A') return (s1=='M'||s1=='R'||s1=='W'||s1=='V'||s1=='H'||s1=='D') ? 1 : 0;
  if (s1 == 'C') return (s2=='M'||s2=='S'||s2=='Y'||s2=='V'||s2=='H'||s2=='B') ? 1 : 0;
  if (s2 == 'C') return (s1=='M'||s1=='S'||s1=='Y'||s1=='V'||s1=='H'||s1=='B') ? 1 : 0;
  if (s1 == 'G') return (s2=='R'||s2=='S'||s2=='K'||s2=='V'||s2=='D'||s2=='B') ? 1 : 0;
  if (s2 == 'G') return (s1=='R'||s1=='S'||s1=='K'||s1=='V'||s1=='D'||s1=='B') ? 1 : 0;
  if (s1 == 'T') return (s2=='W'||s2=='Y'||s2=='K'||s2=='H'||s2=='D'||s2=='B') ? 1 : 0;
  if (s2 == 'T') return (s1=='W'||s1=='Y'||s1=='K'||s1=='H'||s1=='D'||s1=='B') ? 1 : 0;

  /* complementary two-base codes never overlap */
  if ((s1 == 'M' && s2 == 'K') || (s1 == 'K' && s2 == 'M')) return 0;
  if ((s1 == 'R' && s2 == 'Y') || (s1 == 'Y' && s2 == 'R')) return 0;
  if ((s1 == 'W' && s2 == 'S') || (s1 == 'S' && s2 == 'W')) return 0;

  /* otherwise there is at least one overlap */
  return 1;
}

} // namespace delimtools

#endif
