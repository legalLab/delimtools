/*
 * mptp_tree.cpp -- mPTP trees: Newick parsing, rooting and cropping.
 * C++ port of parse_rtree.y, parse_utree.y, lex_rtree.l, lex_utree.l,
 * rtree.c, utree.c and util.c of mPTP.
 *
 *   Copyright (C) 2015-2017 Tomas Flouri (original C code)
 *
 *   This program is free software: you can redistribute it and/or modify
 *   it under the terms of the GNU Affero General Public License as
 *   published by the Free Software Foundation, either version 3 of the
 *   License, or (at your option) any later version.
 *
 *   This program is distributed in the hope that it will be useful,
 *   but WITHOUT ANY WARRANTY; without even the implied warranty of
 *   MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
 *   GNU Affero General Public License for more details.
 *
 *   You should have received a copy of the GNU Affero General Public License
 *   along with this program.  If not, see <http://www.gnu.org/licenses/>.
 */

#include "mptp.h"
#include "shared_r.h"

#include <cmath>
#include <cstdarg>
#include <cstdio>
#include <cstdlib>
#include <cstring>
#include <fstream>
#include <iterator>
#include <sstream>
#include <unordered_map>
#include <unordered_set>

namespace delimtools {
namespace mptp {

/* ------------------------------------------------------------------ errors */

void fatal(const char* format, ...)
{
  char buf[512];
  va_list ap;
  va_start(ap, format);
  std::vsnprintf(buf, sizeof(buf), format, ap);
  va_end(ap);
  throw RError(std::string("mPTP error: ") + buf);
}

/* ---------------------------------------------------------- random numbers */

namespace {
constexpr unsigned long RAND48_MULT_0 = 0xe66d;
constexpr unsigned long RAND48_MULT_1 = 0xdeec;
constexpr unsigned long RAND48_MULT_2 = 0x0005;
constexpr unsigned long RAND48_ADD = 0x000b;

void mptp_randomize(unsigned short* rstate)
{
  unsigned long accu;
  unsigned short temp[2];

  accu = RAND48_MULT_0 * (unsigned long)rstate[0] + RAND48_ADD;
  temp[0] = (unsigned short)accu; /* lower 16 bits */

  accu >>= sizeof(unsigned short) * 8;
  accu += RAND48_MULT_0 * (unsigned long)rstate[1] + RAND48_MULT_1 * (unsigned long)rstate[0];
  temp[1] = (unsigned short)accu; /* middle 16 bits */

  accu >>= sizeof(unsigned short) * 8;
  accu += RAND48_MULT_0 * rstate[2] + RAND48_MULT_1 * rstate[1] + RAND48_MULT_2 * rstate[0];

  rstate[0] = temp[0];
  rstate[1] = temp[1];
  rstate[2] = (unsigned short)accu;
}
} // namespace

void random_init(unsigned short* rstate, long seedval)
{
  /* emulate drand48() seeding */
  rstate[0] = 0x330e;
  rstate[1] = (unsigned short)(seedval & 0xffffl);
  rstate[2] = (unsigned short)(seedval >> 16);
}

double mptp_erand48(unsigned short* rstate)
{
  mptp_randomize(rstate);
  return std::ldexp((double)rstate[0], -48) + std::ldexp((double)rstate[1], -32) +
         std::ldexp((double)rstate[2], -16);
}

long mptp_nrand48(unsigned short* rstate)
{
  mptp_randomize(rstate);
  return ((long)rstate[2] << 15) + ((long)rstate[1] >> 1);
}

/* ------------------------------------------------------------- Newick lexer */

namespace {

enum TokenType { T_END, T_OPAR, T_CPAR, T_COMMA, T_COLON, T_SEMICOLON, T_STRING, T_NUMBER };

struct Token {
  TokenType type = T_END;
  std::string text;
};

/*
 * Reproduces the flex scanner of mPTP: longest match, ties resolved by rule
 * order (NUMBER before STRING), quoted strings kept verbatim (backslash
 * sequences included), '[' and ']' are a fatal syntax error.
 */
class Lexer {
public:
  explicit Lexer(std::string text) : s_(std::move(text)) {}

  Token next()
  {
    const size_t n = s_.size();
    while (pos_ < n) {
      const char c = s_[pos_];
      switch (c) {
      case ':': pos_++; return Token{T_COLON, ""};
      case ';': pos_++; return Token{T_SEMICOLON, ""};
      case ')': pos_++; return Token{T_CPAR, ""};
      case '(': pos_++; return Token{T_OPAR, ""};
      case ',': pos_++; return Token{T_COMMA, ""};
      case '"':
      case '\'': return quoted(c);
      case ' ': case '\t': case '\n': case '\r': pos_++; continue;
      case '[': case ']': fatal("Syntax error (%c)\n", c);
      default: break;
      }

      size_t slen = 1;
      while (pos_ + slen < n && !string_stop(s_[pos_ + slen])) slen++;
      const size_t nlen = number_length();
      Token t;
      t.type = (nlen == slen) ? T_NUMBER : T_STRING;
      t.text = s_.substr(pos_, slen);
      pos_ += slen;
      return t;
    }
    return Token{T_END, ""};
  }

private:
  static bool is_digit(char c) { return c >= '0' && c <= '9'; }

  static bool string_stop(char c)
  {
    return c == ' ' || c == '\t' || c == '\n' || c == '\r' || c == ')' || c == '(' ||
           c == '[' || c == ']' || c == ',' || c == ':' || c == ';';
  }

  /* longest prefix matching [+-]?(([0-9]+\.?[0-9]*)|([0-9]*\.?[0-9]+))([eE][+-]?[0-9]+)? */
  size_t number_length() const
  {
    const size_t n = s_.size();
    size_t p = pos_;
    if (p < n && (s_[p] == '+' || s_[p] == '-')) p++;
    const size_t int_start = p;
    while (p < n && is_digit(s_[p])) p++;
    if (p > int_start) {
      if (p < n && s_[p] == '.') {
        p++;
        while (p < n && is_digit(s_[p])) p++;
      }
    } else {
      if (!(p < n && s_[p] == '.')) return 0;
      size_t q = p + 1;
      while (q < n && is_digit(s_[q])) q++;
      if (q == p + 1) return 0;
      p = q;
    }
    if (p < n && (s_[p] == 'e' || s_[p] == 'E')) {
      size_t q = p + 1;
      if (q < n && (s_[q] == '+' || s_[q] == '-')) q++;
      const size_t exp_start = q;
      while (q < n && is_digit(s_[q])) q++;
      if (q > exp_start) p = q;
    }
    return p - pos_;
  }

  Token quoted(char q)
  {
    const size_t n = s_.size();
    std::string out;
    pos_++; /* opening quote */
    while (pos_ < n) {
      const char ch = s_[pos_];
      if (ch == q) {
        pos_++;
        return Token{T_STRING, out};
      }
      if (ch == '\\' && pos_ + 1 < n) {
        const char nx = s_[pos_ + 1];
        if (nx == q || nx == 'n' || nx == 't' || nx == '\\') {
          out.push_back(ch);
          out.push_back(nx);
          pos_ += 2;
          continue;
        }
      }
      out.push_back(ch);
      pos_++;
    }
    return Token{T_END, ""}; /* unterminated: end of input */
  }

  std::string s_;
  size_t pos_ = 0;
};

/* thrown on a grammar error; the parse then simply fails */
struct SyntaxError {};

class ParserBase {
protected:
  explicit ParserBase(std::string text) : lex_(std::move(text)) {}

  const Token& peek()
  {
    if (!has_la_) {
      la_ = lex_.next();
      has_la_ = true;
    }
    return la_;
  }
  Token take()
  {
    peek();
    has_la_ = false;
    return std::move(la_);
  }
  void expect(TokenType t)
  {
    if (peek().type != t) throw SyntaxError();
    has_la_ = false;
  }
  bool at_label() { return peek().type == T_STRING || peek().type == T_NUMBER; }

  /* optional_label: ( STRING | NUMBER )? */
  std::string optional_label() { return at_label() ? take().text : std::string(); }

  /* optional_length: ( ':' NUMBER )?  -- atof of the number, 0 if absent */
  double optional_length()
  {
    if (peek().type != T_COLON) return 0;
    has_la_ = false;
    if (peek().type != T_NUMBER) throw SyntaxError();
    return std::atof(take().text.c_str());
  }

private:
  Lexer lex_;
  Token la_;
  bool has_la_ = false;
};

/* input: '(' subtree ',' subtree ')' label? length? ';' */
class RParser : public ParserBase {
public:
  RParser(std::string text, double minbr, RTree& tree)
      : ParserBase(std::move(text)), minbr_(minbr), tree_(tree) {}

  void parse()
  {
    RNode* root = tree_.new_node();
    expect(T_OPAR);
    RNode* l = subtree();
    expect(T_COMMA);
    RNode* r = subtree();
    expect(T_CPAR);
    root->label = optional_label();
    root->length = optional_length();
    expect(T_SEMICOLON);
    expect(T_END);

    join(root, l, r);
    root->parent = nullptr;
    root->event = EVENT_COALESCENT;
    tree_.root = root;
  }

private:
  RNode* subtree()
  {
    if (peek().type == T_OPAR) {
      expect(T_OPAR);
      RNode* l = subtree();
      expect(T_COMMA);
      RNode* r = subtree();
      expect(T_CPAR);
      RNode* node = tree_.new_node();
      node->label = optional_label();
      node->length = optional_length();
      node->event = EVENT_COALESCENT;
      join(node, l, r);
      return node;
    }
    if (!at_label()) throw SyntaxError();
    RNode* node = tree_.new_node();
    node->label = take().text;
    node->length = optional_length();
    node->leaves = 1;
    node->event = EVENT_COALESCENT;
    node->edge_count = 0;
    node->edgelen_sum = 0;
    node->max_species_count = 1;
    return node;
  }

  /* per-node summaries computed by the grammar actions of parse_rtree.y */
  void join(RNode* node, RNode* l, RNode* r)
  {
    node->left = l;
    node->right = r;
    node->leaves = l->leaves + r->leaves;
    l->parent = node;
    r->parent = node;

    node->edge_count = l->edge_count + r->edge_count;
    node->edgelen_sum = l->edgelen_sum + r->edgelen_sum;
    if (l->length > minbr_) {
      node->edge_count++;
      node->edgelen_sum += l->length;
    }
    if (r->length > minbr_) {
      node->edge_count++;
      node->edgelen_sum += r->length;
    }

    node->max_species_count = 1;
    if (node->edge_count > 0) node->max_species_count = l->max_species_count + r->max_species_count;
    node->mark = 0;
  }

  double minbr_;
  RTree& tree_;
};

/* input: '(' subtree ',' subtree ',' subtree ')' label? length? ';' */
class UParser : public ParserBase {
public:
  UParser(std::string text, UTree& tree) : ParserBase(std::move(text)), tree_(tree) {}

  void parse()
  {
    UNode* tree = tree_.new_node();
    expect(T_OPAR);
    UNode* a = subtree();
    expect(T_COMMA);
    UNode* b = subtree();
    expect(T_COMMA);
    UNode* c = subtree();
    expect(T_CPAR);
    const std::string label = optional_label();
    optional_length(); /* the root length is ignored */
    expect(T_SEMICOLON);
    expect(T_END);

    tree->next = tree_.new_node();
    tree->next->next = tree_.new_node();
    tree->next->next->next = tree;

    tree->back = a;
    tree->next->back = b;
    tree->next->next->back = c;
    a->back = tree;
    b->back = tree->next;
    c->back = tree->next->next;

    tree->label = tree->next->label = tree->next->next->label = label;

    tree->length = a->length;
    tree->next->length = b->length;
    tree->next->next->length = c->length;

    tree->height = (a->height > b->height)
                       ? ((a->height > c->height) ? a->height + 1 : c->height + 1)
                       : ((b->height > c->height) ? b->height + 1 : c->height + 1);
    tree->next->height = tree->height;
    tree->next->next->height = tree->height;

    tree_.root = tree;
    tree_.tip_count = tips_;
  }

private:
  UNode* subtree()
  {
    if (peek().type == T_OPAR) {
      expect(T_OPAR);
      UNode* a = subtree();
      expect(T_COMMA);
      UNode* b = subtree();
      expect(T_CPAR);
      const std::string label = optional_label();
      const double length = optional_length();

      UNode* node = tree_.new_node();
      node->next = tree_.new_node();
      node->next->next = tree_.new_node();
      node->next->next->next = node;

      node->next->back = a;
      node->next->next->back = b;
      a->back = node->next;
      b->back = node->next->next;

      node->label = node->next->label = node->next->next->label = label;
      node->length = length;
      node->height = (a->height > b->height) ? a->height + 1 : b->height + 1;
      node->next->height = node->height;
      node->next->next->height = node->height;
      node->next->length = a->length;
      node->next->next->length = b->length;
      return node;
    }
    if (!at_label()) throw SyntaxError();
    UNode* node = tree_.new_node();
    node->label = take().text;
    node->length = optional_length();
    node->next = nullptr;
    node->height = 0;
    node->mark = 0;
    tips_++;
    return node;
  }

  UTree& tree_;
  unsigned int tips_ = 0;
};

bool read_file(const char* filename, std::string& out)
{
  std::ifstream in(filename, std::ios::in);
  if (!in) return false;
  std::ostringstream ss;
  ss << in.rdbuf();
  out = ss.str();
  return true;
}

} // namespace

std::unique_ptr<RTree> rtree_parse_newick(const char* filename, double minbr)
{
  std::string text;
  if (!read_file(filename, text)) return nullptr;
  std::unique_ptr<RTree> tree(new RTree());
  try {
    RParser(std::move(text), minbr, *tree).parse();
  } catch (const SyntaxError&) {
    return nullptr;
  }
  return tree;
}

std::unique_ptr<UTree> utree_parse_newick(const char* filename)
{
  std::string text;
  if (!read_file(filename, text)) return nullptr;
  std::unique_ptr<UTree> tree(new UTree());
  try {
    UParser(std::move(text), *tree).parse();
  } catch (const SyntaxError&) {
    return nullptr;
  }
  return tree;
}

/* ------------------------------------------------------------ rooted trees */

namespace {

RNode* clone_node(const RNode* node, RNode* parent, RTree& into)
{
  if (!node) return nullptr;
  RNode* c = into.new_node();
  *c = *node;
  c->vector.clear();
  c->parent = parent;
  c->left = clone_node(node->left, c, into);
  c->right = clone_node(node->right, c, into);
  return c;
}

void query_tipnodes_recursive(RNode* node, std::vector<RNode*>& list)
{
  if (!node) return;
  if (!node->left) {
    list.push_back(node);
    return;
  }
  query_tipnodes_recursive(node->left, list);
  query_tipnodes_recursive(node->right, list);
}

void query_innernodes_recursive(RNode* root, std::vector<RNode*>& list)
{
  if (!root || !root->left) return;
  query_innernodes_recursive(root->left, list); /* postorder */
  query_innernodes_recursive(root->right, list);
  list.push_back(root);
}

int rtree_height(const RNode* node)
{
  if (!node) return 1;
  const int a = rtree_height(node->left);
  const int b = rtree_height(node->right);
  return (a > b ? a : b) + 1;
}

/* fatal error on the first tip label that occurs twice */
template <class NodeT>
void check_unique_tips(const std::vector<NodeT*>& node_list)
{
  std::unordered_set<std::string> seen;
  seen.reserve(node_list.size() * 2);
  for (const NodeT* node : node_list)
    if (!seen.insert(node->label).second) fatal("Duplicate taxon (%s)", node->label.c_str());
}

/* split a comma separated taxon list, checking it like the original */
template <class NodeT>
std::vector<NodeT*> tipstring_nodes(const std::vector<NodeT*>& node_list,
                                    const std::string& tipstring, const char* missing_fmt)
{
  /* labels are unique: load_tree() calls *_check_unique_tips() first */
  std::unordered_map<std::string, size_t> ht;
  ht.reserve(node_list.size() * 2);
  for (size_t i = 0; i < node_list.size(); ++i) ht.emplace(node_list[i]->label, i);

  size_t commas_count = 0;
  for (char ch : tipstring)
    if (ch == ',') commas_count++;

  std::vector<NodeT*> out;
  const char* s = tipstring.c_str();
  while (*s) {
    const size_t taxon_len = std::strcspn(s, ",");
    if (!taxon_len) fatal("Erroneous prune list format (double comma)/taxon missing");
    const std::string taxon(s, taxon_len);
    const auto it = ht.find(taxon);
    if (it == ht.end()) fatal(missing_fmt, taxon.c_str());
    out.push_back(node_list[it->second]);
    s += taxon_len;
    if (*s == ',') s += 1;
  }

  /* the original reported commas + 1 tips; a trailing comma left a NULL slot */
  if (out.size() != commas_count + 1)
    fatal("Erroneous prune list format (double comma)/taxon missing");
  return out;
}

RNode* rtree_lca(RNode* root, const std::vector<RNode*>& tip_nodes)
{
  const size_t count = tip_nodes.size();
  const int height = rtree_height(root);
  std::vector<std::vector<RNode*>> path(count, std::vector<RNode*>((size_t)height));
  std::vector<int> path_len(count);

  /* paths tip -> root */
  for (size_t i = 0; i < count; ++i) {
    int k = 0;
    for (RNode* t = tip_nodes[i]; t; t = t->parent) path[i][k++] = t;
    path_len[i] = k;
  }

  /* walk down from the root: the LCA is the last common node */
  RNode* lca = nullptr;
  while (!lca) {
    for (size_t i = 0; i < count; ++i) --path_len[i];
    for (size_t i = 1; i < count; ++i) {
      if (path_len[i - 1] < 0 || path_len[i] < 0) fatal("Unable to find the outgroup LCA");
      if (path[i - 1][path_len[i - 1]] != path[i][path_len[i]]) {
        lca = path[i][path_len[i] + 1];
        break;
      }
    }
  }
  return lca;
}

} // namespace

std::unique_ptr<RTree> RTree::clone() const
{
  std::unique_ptr<RTree> t(new RTree());
  t->root = clone_node(root, nullptr, *t);
  return t;
}

int rtree_query_tipnodes(RNode* root, std::vector<RNode*>& node_list)
{
  node_list.clear();
  if (!root) return 0;
  if (!root->left) {
    node_list.push_back(root);
    return 1;
  }
  query_tipnodes_recursive(root->left, node_list);
  query_tipnodes_recursive(root->right, node_list);
  return (int)node_list.size();
}

int rtree_query_innernodes(RNode* root, std::vector<RNode*>& node_list)
{
  node_list.clear();
  if (!root || !root->left) return 0;
  query_innernodes_recursive(root->left, node_list);
  query_innernodes_recursive(root->right, node_list);
  node_list.push_back(root);
  return (int)node_list.size();
}

void rtree_reset_info(RNode* root, double minbr)
{
  if (!root->left) {
    root->leaves = 1;
    root->edge_count = 0;
    root->edgelen_sum = 0;
    return;
  }

  rtree_reset_info(root->left, minbr);
  rtree_reset_info(root->right, minbr);

  root->leaves = root->left->leaves + root->right->leaves;
  root->edge_count = root->left->edge_count + root->right->edge_count;
  root->edgelen_sum = root->left->edgelen_sum + root->right->edgelen_sum;

  if (root->left->length > minbr) {
    root->edge_count++;
    root->edgelen_sum += root->left->length;
  }
  if (root->right->length > minbr) {
    root->edge_count++;
    root->edgelen_sum += root->right->length;
  }
}

void rtree_check_unique_tips(RNode* root)
{
  std::vector<RNode*> tips;
  rtree_query_tipnodes(root, tips);
  check_unique_tips(tips);
}

RNode* get_outgroup_lca(RNode* root, const std::string& outgroup)
{
  std::vector<RNode*> tips;
  rtree_query_tipnodes(root, tips);
  const std::vector<RNode*> og_tips =
      tipstring_nodes(tips, outgroup, "Taxon %s in does not appear in the tree");
  return (og_tips.size() > 1) ? rtree_lca(root, og_tips) : og_tips[0];
}

/*
 * Remove the subtree rooted at crop_root.  Returns the new root, or nullptr
 * when fewer than two tips would remain.
 */
RNode* rtree_crop(RTree& tree, RNode* crop_root, double minbr)
{
  RNode* root = tree.root;
  if (root->leaves - crop_root->leaves < 2) return nullptr;

  if (crop_root->parent == root) {
    /* the sibling subtree becomes the new tree */
    RNode* new_root = (root->left == crop_root) ? root->right : root->left;
    new_root->parent = nullptr;
    rtree_reset_info(new_root, minbr);
    tree.root = new_root;
    return new_root;
  }

  /* bypass the parent B of crop_root: its other child C hangs from B's parent */
  RNode* b = crop_root->parent;
  RNode* c = (b->left == crop_root) ? b->right : b->left;

  c->parent = b->parent;
  if (b->parent->left == b) b->parent->left = c;
  else b->parent->right = c;

  c->length += b->length;

  rtree_reset_info(root, minbr);
  return root;
}

/* ---------------------------------------------------------- unrooted trees */

namespace {

void utree_query_tipnodes_recursive(UNode* node, std::vector<UNode*>& list)
{
  if (!node->next) {
    list.push_back(node);
    return;
  }
  utree_query_tipnodes_recursive(node->next->back, list);
  utree_query_tipnodes_recursive(node->next->next->back, list);
}

void utree_query_tipnodes(UNode* root, std::vector<UNode*>& list)
{
  list.clear();
  if (!root) return;
  if (!root->next) root = root->back;
  utree_query_tipnodes_recursive(root->back, list);
  utree_query_tipnodes_recursive(root->next->back, list);
  utree_query_tipnodes_recursive(root->next->next->back, list);
}

RNode* utree_rtree(const UNode* unode, RTree& into)
{
  RNode* rnode = into.new_node();
  rnode->event = EVENT_COALESCENT;
  rnode->label = unode->label;
  rnode->length = unode->length;
  rnode->mark = 0;

  if (!unode->next) {
    rnode->left = nullptr;
    rnode->right = nullptr;
    return rnode;
  }

  rnode->left = utree_rtree(unode->next->back, into);
  rnode->right = utree_rtree(unode->next->next->back, into);
  rnode->left->parent = rnode;
  rnode->right->parent = rnode;
  return rnode;
}

int cb_outgroup(UNode* node)
{
  if (!node->next) return 0; /* tip */

  if (node->next->back->mark == 1 || node->next->next->back->mark == 1) node->mark = 1;
  else node->mark = 0;

  node->next->mark = node->next->back->mark;
  node->next->next->mark = node->next->next->back->mark;
  return node->mark;
}

void utree_traverse_postorder_recursive(UNode* node, std::vector<UNode*>& out)
{
  if (!node->next) {
    if (cb_outgroup(node)) out.push_back(node);
    return;
  }
  utree_traverse_postorder_recursive(node->next->back, out);
  utree_traverse_postorder_recursive(node->next->next->back, out);
  if (cb_outgroup(node)) out.push_back(node);
}

UNode* utree_lca(const std::vector<UNode*>& tip_nodes)
{
  for (UNode* t : tip_nodes) t->mark = 1;

  /* inner nodes of the subtree spanned by the outgroup */
  std::vector<UNode*> path;
  UNode* root = tip_nodes[0]->back;
  if (root->next) {
    utree_traverse_postorder_recursive(root->back, path);
    utree_traverse_postorder_recursive(root, path);
  }

  /* exactly one inner node may lack a mark in one of its three directions:
     it is the root of the outgroup subtree */
  int root_count = 0;
  UNode* lca = nullptr;
  for (UNode* p : path)
    if (!(p->mark && p->next->mark && p->next->next->mark)) {
      root_count++;
      lca = p;
    }

  if (root_count != 1) return nullptr;
  while (lca->mark == 1) lca = lca->next;
  return lca;
}

} // namespace

UNode* utree_longest_branchtip(UNode* node, unsigned int tip_count)
{
  std::vector<UNode*> tips;
  utree_query_tipnodes(node, tips);
  (void)tip_count;

  unsigned int index = 0;
  double branch_length = 0;
  for (unsigned int i = 0; i < tips.size(); ++i)
    if (tips[i]->length > branch_length) {
      index = i;
      branch_length = tips[i]->length;
    }
  return tips[index];
}

void utree_check_unique_tips(UNode* root)
{
  std::vector<UNode*> tips;
  utree_query_tipnodes(root, tips);
  check_unique_tips(tips);
}

UNode* utree_outgroup_lca(UNode* root, unsigned int tip_count, const std::string& outgroup)
{
  std::vector<UNode*> tips;
  utree_query_tipnodes(root, tips);
  (void)tip_count;
  const std::vector<UNode*> og_tips =
      tipstring_nodes(tips, outgroup, "Taxon %s does not appear in the tree");
  if (og_tips.size() == 1) return og_tips[0];
  /* all tips of the desired subtree must be listed */
  return utree_lca(og_tips);
}

std::unique_ptr<RTree> utree_crop(UNode* lca, double minbr)
{
  if (!lca->back->next) return nullptr; /* the back of the lca is a tip */

  std::unique_ptr<RTree> t(new RTree());
  RNode* root = t->new_node();
  root->left = utree_rtree(lca->back->next->back, *t);
  root->right = utree_rtree(lca->back->next->next->back, *t);
  root->parent = nullptr;
  root->length = 0;
  root->mark = 0;
  root->left->parent = root;
  root->right->parent = root;
  t->root = root;

  rtree_reset_info(root, minbr);
  return t;
}

std::unique_ptr<RTree> utree_convert_rtree(UNode* outgroup, double minbr)
{
  std::unique_ptr<RTree> t(new RTree());
  RNode* root = t->new_node();
  root->left = utree_rtree(outgroup, *t);
  root->right = utree_rtree(outgroup->back, *t);
  root->left->parent = root;
  root->right->parent = root;

  root->left->length /= 2;
  root->right->length /= 2;

  root->length = 0;
  root->parent = nullptr;
  root->event = EVENT_COALESCENT;
  root->mark = 0;
  t->root = root;

  rtree_reset_info(root, minbr);
  return t;
}

} // namespace mptp
} // namespace delimtools
