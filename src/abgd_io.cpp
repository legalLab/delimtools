/*
 * abgd_io.cpp -- ABGD input routines, C++ port of main_abgd.c.
 *
 *   Copyright (C) 2008-2013 G Achaz (original C code)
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
 * Reads an aligned FASTA file (computing the distance matrix), or a Phylip /
 * MEGA distance matrix, and builds the grid of prior distances.  Parsing
 * follows the original character by character; fixed-size buffers were
 * replaced by growable strings, and loops that never terminated on a
 * premature end of file now stop there.
 */

#include "abgd.h"
#include "shared_r.h"

#include <cctype>
#include <cmath>
#include <cstdlib>
#include <cstring>

namespace delimtools {
namespace abgd {

namespace {

[[noreturn]] void fatal(int code)
{
  char buf[64];
  std::snprintf(buf, sizeof(buf), "abgd: fatal error (code %d)", code);
  throw RError(buf);
}

/*
 * Read one FASTA record.  Returns false at end of file (the record read so
 * far is still stored) or when the stream is not at a '>'.
 */
bool read_fasta_sequence(std::FILE* f, FastaSeq& laseq)
{
  static const char nucs[] = "ATGC-+NMRWSYKVHDBNZ";
  int c = std::fgetc(f);
  if (c != '>') return false;

  std::string name;
  for (;;) {
    c = std::fgetc(f);
    if (c == '\n' || c == '\r' || c == EOF) break; /* no weird chars in names */
    name.push_back((char)c);
  }
  laseq.name = name;

  std::string seq;
  for (;;) {
    c = std::fgetc(f);
    if (c == EOF) break;
    if (c == '>') { /* put back the next record marker */
      std::ungetc(c, f);
      break;
    }
    if (c != '\n' && c != '\r' && c != '\t' && c != ' ') {
      if (std::strchr(nucs, std::toupper(c)) == nullptr) {
        r_warnf("Your data contains at least one other symbol than ATGC-+NMRWSYKVHDBNZ<BR>"
                "Please correct it\n");
        fatal(1);
      }
      seq.push_back((char)std::toupper(c));
    }
  }
  laseq.seq = seq;
  return c != EOF;
}

/* Position (1-based) of c in l, 0 if absent. */
int my_index(const std::string& l, char c)
{
  const size_t pos = l.find(c);
  return pos == std::string::npos ? 0 : (int)pos + 1;
}

/*
 * Emulates fscanf(f, "%[^\n]\n", line): read a non-empty run of non-newline
 * characters (leaving `line` untouched if there is none), then skip all
 * following white space.
 */
void scan_line(std::FILE* f, std::string& line)
{
  int c = std::fgetc(f);
  if (c == EOF) return;
  if (c == '\n') { std::ungetc(c, f); return; }
  line.clear();
  while (c != EOF && c != '\n') {
    line.push_back((char)c);
    c = std::fgetc(f);
  }
  if (c == EOF) return;
  while ((c = std::fgetc(f)) != EOF && std::isspace(c)) {}
  if (c != EOF) std::ungetc(c, f);
}

/* MEGA matrix: output can be customised a lot... */
void read_matrix_mega(std::FILE* f_in, DistanceMatrix& my_mat)
{
  std::string ligne;
  int lower = -1;
  (void)lower;

  my_mat.n = 0;
  r_printf("Read Mega Format\n");

  /* header */
  for (;;) {
    scan_line(f_in, ligne);
    for (char& ch : ligne) ch = (char)std::toupper((unsigned char)ch);

    if (std::feof(f_in)) { r_warnf("pb reading file...\n"); fatal(1); }

    if (ligne.find(" OF TAXA :") != std::string::npos)
      my_mat.n = std::atoi(std::strchr(ligne.c_str(), ':') + 1);

    const size_t ntaxa = ligne.find("NTAXA=");
    if (ntaxa != std::string::npos)
      my_mat.n = std::atoi(std::strchr(ligne.c_str() + ntaxa, '=') + 1);

    if (ligne.find("DATAFORMAT=") != std::string::npos) {
      if (ligne.find("LOWERLEFT") != std::string::npos) lower = 1;
      else if (ligne.find("UPPERRIGHT") != std::string::npos) lower = 0;
      else { r_warnf("Unknown data format\n"); fatal(1); }
    }
    if (!ligne.empty() && ligne[0] != '!' && ligne.find(';') != std::string::npos)
      break; /* reached the species description line */
  }

  r_printf("%ld data\n", my_mat.n);
  if (my_mat.n == 0) {
    r_warnf("abgd was not able to read your MEGA file: [TAXA] number not in the header\n");
    fatal(1);
  }

  const long n = my_mat.n;
  my_mat.resize(n);
  my_mat.ratio_ts_tv = 0; /* overwritten by the caller */

  /* species names */
  long a = 0;
  for (;;) {
    int lindex = 0;
    do {
      scan_line(f_in, ligne);
    } while (ligne.size() <= 1 && !std::feof(f_in)); /* skip white lines */

    if (ligne.size() <= 1) break;

    if (ligne.find('#') != std::string::npos) lindex = my_index(ligne, '#');
    else if (ligne.find(']') != std::string::npos) lindex = my_index(ligne, ']');
    else lindex = 0;

    std::string nm = ligne.substr((size_t)lindex);
    for (char& ch : nm)
      if (ch == '(' || ch == ')') ch = '_';
    my_mat.names[a] = nm;

    a++;
    if (a == n) break;
  }

  int letter;
  do {
    letter = std::fgetc(f_in);
    if (std::feof(f_in)) { r_warnf("error reading values\n"); fatal(1); }
  } while (letter != ']'); /* last line read may be very long... */

  letter = std::fgetc(f_in); /* be sure we are on line 1 of matrix */
  for (a = 0; a < n; a++) {
    while (letter != ']' && !std::feof(f_in)) /* reading after the name */
      letter = std::fgetc(f_in);

    if (std::feof(f_in)) { r_warnf("problem reading your file\n"); fatal(1); }

    for (long b = 0; b <= a; b++) {
      char nombre[17];
      int c = 0;
      while ((letter = std::fgetc(f_in)) == ' ') {}
      if (std::feof(f_in)) break;
      while (letter != ' ' && letter != '\n' && letter != 10 && letter != 13 && letter != '[') {
        if (letter == ',') letter = '.';
        if (letter == '?') {
          r_warnf("**Warning distance between %s and %s is unknown,exiting<BR>\n",
                   my_mat.names[a].c_str(), my_mat.names[b].c_str());
          fatal(1);
        }
        nombre[c] = (char)letter;
        c++;
        if (c > 15) { r_warnf("too much char %d \n", letter); break; }
        letter = std::fgetc(f_in);
        if (std::feof(f_in)) break;
      }
      nombre[c] = '\0';
      if (c == 0) my_mat.dist[b][a] = my_mat.dist[a][b] = 0;
      else my_mat.dist[b][a] = my_mat.dist[a][b] = std::strtod(nombre, nullptr);
    }

    while (letter != 10 && letter != ']' && letter != 13 && letter != '\n' && !std::feof(f_in))
      letter = std::fgetc(f_in); /* go to end of line */
    if (a != n - 1 && std::feof(f_in)) { r_warnf("pb reading matrix CSV\n"); fatal(1); }
  }
}

} // namespace

/* Read a FASTA file and compute the distance matrix according to method. */
DistanceMatrix compute_dis(std::FILE* f, int method, float ts_tv)
{
  std::vector<FastaSeq> seqs;
  bool more = true;
  while (more) {
    seqs.emplace_back();
    more = read_fasta_sequence(f, seqs.back());
  }

  if (!check_names(seqs)) {
    r_warnf("Two seqs found with same name. Exit\n");
    fatal(1);
  }
  return get_dist_mat(seqs, method, ts_tv);
}

/* Phylip or MEGA distance file -> distance matrix. */
DistanceMatrix read_distmat(std::FILE* f_in, float ts_tv)
{
  DistanceMatrix my_mat;
  const int first_c = std::fgetc(f_in);
  std::rewind(f_in);

  if (first_c == '#') {
    read_matrix_mega(f_in, my_mat);
  } else {
    r_printf("Phylip distance file\n");
    long n = 0;
    int letter, kk = 0;
    if (std::fscanf(f_in, "%ld", &n) != 1) n = 0;
    while ((letter = std::fgetc(f_in)) != '\n' && !std::feof(f_in)) kk++;

    if (std::feof(f_in)) { r_warnf("Pb with file\n"); fatal(1); }

    if (kk > 10) {
      r_warnf("There might be a problem with your Phylip distance file\n");
      r_warnf("If you have a MEGA file stop this by hitting ctrL C and check the help\n");
    }

    my_mat.resize(n);
    for (long a = 0; a < n; a++) {
      std::string nm;
      while ((letter = std::fgetc(f_in)) != ' ' && letter != '\t' && letter != EOF)
        if ((int)nm.size() < SIZE_NAME_DIST - 1) nm.push_back((char)letter);
      my_mat.names[a] = nm;

      for (long b = 0; b < n; b++)
        if (std::fscanf(f_in, "%lf", &my_mat.dist[a][b]) != 1) {}

      while ((letter = std::fgetc(f_in)) != '\n' && letter != '\t' && letter != EOF) {}
    }
  }

  my_mat.ratio_ts_tv = ts_tv;
  return my_mat;
}

/* Logarithmic grid of nbStepsABGD prior distances in [minDist, MaxDist]. */
std::vector<double> compute_my_dist(double minDist, double MaxDist, int nbStepsABGD)
{
  /* at least two slots: the original wrote myDist[1] even for one step */
  std::vector<double> myDist(static_cast<size_t>(nbStepsABGD > 2 ? nbStepsABGD : 2));
  myDist[0] = minDist;

  const double myScale = std::log10(MaxDist / myDist[0]) / (float)(nbStepsABGD - 1.0);
  const double myInit = std::log10(myDist[0]);

  int ii;
  for (ii = 1; ii < nbStepsABGD - 1; ii++)
    myDist[ii] = std::pow(10, myInit + (myScale * ii));
  if (ii >= 0) myDist[ii] = MaxDist;

  return myDist;
}

} // namespace abgd
} // namespace delimtools
