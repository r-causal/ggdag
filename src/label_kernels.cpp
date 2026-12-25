// Compiled kernels of the automatic label placer.
//
// Each kernel computes exactly what the R code it stands in for computes:
// the same operations on the same doubles in the same order, so its results
// are bit-identical to that code's. Contracting a multiply and an add into
// one fused instruction rounds once where R rounds twice, so contraction is
// turned off for this file here rather than with a compiler flag, which
// would not be portable: Clang honours the standard pragma, and GCC, which
// ignores it, takes its own. The pragmas come before every function they
// must govern. On arm64 macOS both branches have been run against the R
// kernels, the Clang one and the GCC one under GCC 16, which without its
// pragma contracts and fails test-label-auto-kernels.R and
// test-label-auto-exactness.R; on x86_64 those tests run wherever the
// package's checks do. Neither pragma survives every flag: Clang ignores
// its pragma under -ffp-contract=fast, which -ffast-math implies, and
// -ffast-math also lets either compiler reorder sums, so a build with
// either flag can round differently from R.
#if defined(__clang__)
#pragma STDC FP_CONTRACT OFF
#elif defined(__GNUC__)
#pragma GCC optimize("fp-contract=off")
#endif

#include <cmath>
#include <vector>

#include "cpp11.hpp"

using namespace cpp11::literals;

namespace {

// pmax() and pmin() of two doubles: a NaN in either is the result.
inline double r_pmax(double a, double b) {
  if (std::isnan(b)) return b;
  if (std::isnan(a)) return a;
  return b > a ? b : a;
}

inline double r_pmin(double a, double b) {
  if (std::isnan(b)) return b;
  if (std::isnan(a)) return a;
  return b < a ? b : a;
}

// A count held in a double, as a length: 0 when it is not positive or is
// NaN, which converting to an integer type directly leaves undefined. The
// inputs are checked before they get here, so this only keeps a bad one
// from walking memory.
inline R_xlen_t whole_count(double x) {
  return x > 0 ? static_cast<R_xlen_t>(x) : 0;
}

// The number of elements of the sorted `v` below `x` (`findInterval(x, v,
// left.open = TRUE)`) and at or below it (`findInterval(x, v)`).
R_xlen_t count_below(const cpp11::doubles& v, double x) {
  R_xlen_t lo = 0, hi = v.size();
  while (lo < hi) {
    R_xlen_t mid = lo + (hi - lo) / 2;
    if (v[mid] < x) lo = mid + 1; else hi = mid;
  }
  return lo;
}

R_xlen_t count_at_or_below(const cpp11::doubles& v, double x) {
  R_xlen_t lo = 0, hi = v.size();
  while (lo < hi) {
    R_xlen_t mid = lo + (hi - lo) / 2;
    if (v[mid] <= x) lo = mid + 1; else hi = mid;
  }
  return lo;
}

// The length R's elementwise arithmetic gives arguments of these lengths.
R_xlen_t recycled_length(std::initializer_list<R_xlen_t> len) {
  R_xlen_t n = 0;
  for (R_xlen_t l : len) {
    if (l == 0) return 0;
    if (l > n) n = l;
  }
  return n;
}

inline double rect_point_dist1(double xmin, double ymin, double xmax,
                               double ymax, double px, double py) {
  double dx = r_pmax(r_pmax(xmin - px, px - xmax), 0);
  double dy = r_pmax(r_pmax(ymin - py, py - ymax), 0);
  return std::sqrt(dx * dx + dy * dy);
}

inline double dist_to_edge1(double px, double py, double x, double y,
                            double xend, double yend) {
  double dx = xend - x;
  double dy = yend - y;
  double len2 = dx * dx + dy * dy;
  double t = ((px - x) * dx + (py - y) * dy) / len2;
  if (std::isnan(t) && !R_IsNA(t)) t = 0;
  t = r_pmin(r_pmax(t, 0), 1);
  double ex = px - (x + t * dx);
  double ey = py - (y + t * dy);
  return std::sqrt(ex * ex + ey * ey);
}

// Whether the segment from (x1, y1) to (x2, y2) meets the rectangle, by
// clipping it to each of the rectangle's four sides.
inline bool segment_meets_rect(double xmin, double ymin, double xmax,
                               double ymax, double x1, double y1, double x2,
                               double y2) {
  double p[4] = {x1 - x2, x2 - x1, y1 - y2, y2 - y1};
  double q[4] = {x1 - xmin, xmax - x1, y1 - ymin, ymax - y1};
  double enter = 0, exit = 1;
  bool outside = false;
  for (int k = 0; k < 4; k++) {
    bool zero = p[k] == 0;
    if (zero && q[k] < 0) outside = true;
    double t_hit = q[k] / p[k];
    if (!zero && p[k] < 0) enter = r_pmax(enter, t_hit);
    if (!zero && p[k] > 0) exit = r_pmin(exit, t_hit);
  }
  return !outside && enter <= exit;
}

// The distance from a segment to a rectangle it does not meet: the least of
// its ends' distances to the rectangle and the rectangle's corners'
// distances to it.
inline double segment_rect_gap(double xmin, double ymin, double xmax,
                               double ymax, double x1, double y1, double x2,
                               double y2) {
  double dist = rect_point_dist1(xmin, ymin, xmax, ymax, x1, y1);
  dist = r_pmin(dist, rect_point_dist1(xmin, ymin, xmax, ymax, x2, y2));
  dist = r_pmin(dist, dist_to_edge1(xmin, ymin, x1, y1, x2, y2));
  dist = r_pmin(dist, dist_to_edge1(xmin, ymax, x1, y1, x2, y2));
  dist = r_pmin(dist, dist_to_edge1(xmax, ymin, x1, y1, x2, y2));
  dist = r_pmin(dist, dist_to_edge1(xmax, ymax, x1, y1, x2, y2));
  return dist;
}

// The cells of a cell index a rectangle touches, as the first column and
// row and the number of each.
struct cell_span {
  double col_from, row_from, n_col, n_row;
};

inline cell_span touched_cells(double xmin, double ymin, double xmax,
                               double ymax, double cell, double col0,
                               double row0, double n_cols, double n_rows) {
  double cf = r_pmax(std::floor(xmin / cell) - col0, 0);
  double ct = r_pmin(std::floor(xmax / cell) - col0, n_cols - 1);
  double rf = r_pmax(std::floor(ymin / cell) - row0, 0);
  double rt = r_pmin(std::floor(ymax / cell) - row0, n_rows - 1);
  return {cf, rf, r_pmax(0, ct - cf + 1), r_pmax(0, rt - rf + 1)};
}

// The id of the `k`th cell, 0-based and column-major, of a span of cells.
inline R_xlen_t span_cell(const cell_span& s, R_xlen_t k, double n_rows) {
  double kk = static_cast<double>(k);
  double qq = std::floor(kk / s.n_row);
  double id = (s.col_from + qq) * n_rows + s.row_from + (kk - qq * s.n_row);
  return static_cast<R_xlen_t>(id);
}

// The parts of a row index from label_row_index() the kernels read.
struct row_index {
  cpp11::doubles key;
  cpp11::integers order;
  double row0, n_rows, span, x0, height;
};

// label_row_run() for one row and one span: the first and last positions,
// 1-based, of the keys between `lo` and `hi` in that row.
inline void row_run(const row_index& ix, double row, double lo, double hi,
                    R_xlen_t& first, R_xlen_t& last) {
  double base = row * ix.span;
  double from = base + r_pmin(r_pmax(lo - ix.x0, 0), ix.span);
  double to = base + r_pmin(r_pmax(hi - ix.x0, 0), ix.span);
  first = count_below(ix.key, from) + 1;
  last = count_at_or_below(ix.key, to);
}

}  // namespace

[[cpp11::register]]
cpp11::doubles lk_rect_point_dist(cpp11::doubles xmin, cpp11::doubles ymin,
                                  cpp11::doubles xmax, cpp11::doubles ymax,
                                  cpp11::doubles px, cpp11::doubles py) {
  R_xlen_t l0 = xmin.size(), l1 = ymin.size(), l2 = xmax.size(),
           l3 = ymax.size(), l4 = px.size(), l5 = py.size();
  R_xlen_t n = recycled_length({l0, l1, l2, l3, l4, l5});
  cpp11::writable::doubles out(n);
  for (R_xlen_t i = 0; i < n; i++) {
    out[i] = rect_point_dist1(xmin[i % l0], ymin[i % l1], xmax[i % l2],
                              ymax[i % l3], px[i % l4], py[i % l5]);
  }
  return out;
}

[[cpp11::register]]
cpp11::doubles lk_dist_to_edge(cpp11::doubles px, cpp11::doubles py,
                               cpp11::doubles x, cpp11::doubles y,
                               cpp11::doubles xend, cpp11::doubles yend) {
  R_xlen_t l0 = px.size(), l1 = py.size(), l2 = x.size(), l3 = y.size(),
           l4 = xend.size(), l5 = yend.size();
  R_xlen_t n = recycled_length({l0, l1, l2, l3, l4, l5});
  cpp11::writable::doubles out(n);
  for (R_xlen_t i = 0; i < n; i++) {
    out[i] = dist_to_edge1(px[i % l0], py[i % l1], x[i % l2], y[i % l3],
                           xend[i % l4], yend[i % l5]);
  }
  return out;
}

[[cpp11::register]]
cpp11::doubles lk_rect_overlap_area(cpp11::doubles axmin, cpp11::doubles aymin,
                                    cpp11::doubles axmax, cpp11::doubles aymax,
                                    cpp11::doubles bxmin, cpp11::doubles bymin,
                                    cpp11::doubles bxmax,
                                    cpp11::doubles bymax) {
  R_xlen_t l0 = axmin.size(), l1 = aymin.size(), l2 = axmax.size(),
           l3 = aymax.size(), l4 = bxmin.size(), l5 = bymin.size(),
           l6 = bxmax.size(), l7 = bymax.size();
  R_xlen_t n = recycled_length({l0, l1, l2, l3, l4, l5, l6, l7});
  cpp11::writable::doubles out(n);
  for (R_xlen_t i = 0; i < n; i++) {
    double w = r_pmax(0, r_pmin(axmax[i % l2], bxmax[i % l6]) -
                           r_pmax(axmin[i % l0], bxmin[i % l4]));
    double h = r_pmax(0, r_pmin(aymax[i % l3], bymax[i % l7]) -
                           r_pmax(aymin[i % l1], bymin[i % l5]));
    out[i] = w * h;
  }
  return out;
}

// rect_segment_dist() for rectangles and segments of one common length.
[[cpp11::register]]
cpp11::doubles lk_rect_segment_dist(cpp11::doubles xmin, cpp11::doubles ymin,
                                    cpp11::doubles xmax, cpp11::doubles ymax,
                                    cpp11::doubles x1, cpp11::doubles y1,
                                    cpp11::doubles x2, cpp11::doubles y2) {
  R_xlen_t n = xmin.size();
  cpp11::writable::doubles out(n);
  for (R_xlen_t i = 0; i < n; i++) {
    bool meets = segment_meets_rect(xmin[i], ymin[i], xmax[i], ymax[i],
                                    x1[i], y1[i], x2[i], y2[i]);
    out[i] = meets ? 0
                   : segment_rect_gap(xmin[i], ymin[i], xmax[i], ymax[i],
                                      x1[i], y1[i], x2[i], y2[i]);
  }
  return out;
}

// label_cell_pairs(): the pairs of boxes and the indexed points in the cells
// each box touches, with the number of (box, cell) pairs walked as `work`.
[[cpp11::register]]
cpp11::list lk_cell_pairs(cpp11::integers start, cpp11::integers order,
                          double cell, double col0, double row0, double n_cols,
                          double n_rows, cpp11::doubles xmin,
                          cpp11::doubles ymin, cpp11::doubles xmax,
                          cpp11::doubles ymax) {
  R_xlen_t n_box = xmin.size();
  std::vector<cell_span> spans(n_box);
  std::vector<R_xlen_t> n_cell(n_box);
  double work = 0;
  R_xlen_t total = 0;
  for (R_xlen_t b = 0; b < n_box; b++) {
    cell_span s = touched_cells(xmin[b], ymin[b], xmax[b], ymax[b], cell,
                                col0, row0, n_cols, n_rows);
    spans[b] = s;
    double cells = s.n_col * s.n_row;
    n_cell[b] = whole_count(cells);
    work += cells;
    for (R_xlen_t k = 0; k < n_cell[b]; k++) {
      R_xlen_t c = span_cell(s, k, n_rows);
      total += start[c + 1] - start[c];
    }
  }
  cpp11::writable::integers box(total), point(total);
  R_xlen_t at = 0;
  for (R_xlen_t b = 0; b < n_box; b++) {
    for (R_xlen_t k = 0; k < n_cell[b]; k++) {
      R_xlen_t c = span_cell(spans[b], k, n_rows);
      for (R_xlen_t pos = start[c]; pos < start[c + 1]; pos++) {
        box[at] = static_cast<int>(b + 1);
        point[at] = order[pos];
        at++;
      }
    }
  }
  return cpp11::writable::list(
      {"box"_nm = box, "point"_nm = point, "work"_nm = work});
}

// sparse_row_sums(): each row summed in increasing column order in the
// accumulator rowSums() uses: long double, or double on an R built without
// long double, which `long_double` says.
[[cpp11::register]]
cpp11::doubles lk_sparse_row_sums(cpp11::integers row, cpp11::integers col,
                                  cpp11::doubles value, int n,
                                  bool long_double) {
  R_xlen_t m = row.size();
  cpp11::writable::doubles out(static_cast<R_xlen_t>(n));
  for (int i = 0; i < n; i++) out[i] = 0;
  if (m == 0) return out;
  // bucket the entries by row, keeping their order within a row
  std::vector<R_xlen_t> first(n + 1, 0);
  for (R_xlen_t k = 0; k < m; k++) first[row[k]]++;
  bool all_single = true;
  for (int i = 1; i <= n; i++) {
    if (first[i] > 1) all_single = false;
  }
  if (all_single) {
    for (R_xlen_t k = 0; k < m; k++) out[row[k] - 1] = value[k];
    return out;
  }
  // first[i] becomes the start of row i (1-based rows, slot 0 unused)
  R_xlen_t at = 0;
  for (int i = 1; i <= n; i++) {
    R_xlen_t count = first[i];
    first[i] = at;
    at += count;
  }
  std::vector<int> bc(m);
  std::vector<double> bv(m);
  std::vector<R_xlen_t> fill(first);
  for (R_xlen_t k = 0; k < m; k++) {
    R_xlen_t p = fill[row[k]]++;
    bc[p] = col[k];
    bv[p] = value[k];
  }
  for (int i = 1; i <= n; i++) {
    R_xlen_t lo = first[i], hi = fill[i];
    if (hi - lo == 0) continue;
    // order the row's entries by column
    for (R_xlen_t a = lo + 1; a < hi; a++) {
      int kc = bc[a];
      double kv = bv[a];
      R_xlen_t b = a;
      while (b > lo && bc[b - 1] > kc) {
        bc[b] = bc[b - 1];
        bv[b] = bv[b - 1];
        b--;
      }
      bc[b] = kc;
      bv[b] = kv;
    }
    if (long_double) {
      long double acc = 0;
      for (R_xlen_t a = lo; a < hi; a++) acc += bv[a];
      out[i - 1] = static_cast<double>(acc);
    } else {
      double acc = 0;
      for (R_xlen_t a = lo; a < hi; a++) acc += bv[a];
      out[i - 1] = acc;
    }
  }
  return out;
}

// row_box_counts(): the number of indexed points within `margin` of each
// box, with the work label_row_run() and rect_point_dist() count.
[[cpp11::register]]
cpp11::list lk_row_box_counts(cpp11::doubles key, cpp11::integers order,
                              double row0, double n_rows, double span,
                              double x0, double height, cpp11::doubles xmin,
                              cpp11::doubles ymin, cpp11::doubles xmax,
                              cpp11::doubles ymax, double margin,
                              cpp11::doubles px, cpp11::doubles py,
                              double slack) {
  row_index ix{key, order, row0, n_rows, span, x0, height};
  R_xlen_t n = xmin.size();
  std::vector<int> cnt(n, 0);
  double n_rows_wide = 0, n_inner = 0, n_points = 0;
  if (n > 0 && key.size() > 0) {
    double h = ix.height;
    for (R_xlen_t b = 0; b < n; b++) {
      double lo = ymin[b] - margin - slack;
      double hi = ymax[b] + margin + slack;
      double from = r_pmax(std::floor(lo / h) - ix.row0, 0);
      double to = r_pmin(std::floor(hi / h) - ix.row0, ix.n_rows - 1);
      R_xlen_t nr = whole_count(to - from + 1);
      for (R_xlen_t r = 0; r < nr; r++) {
        double row = from + static_cast<double>(r + 1) - 1;
        double bottom = (row + ix.row0) * h;
        bool interior =
            bottom - slack >= ymin[b] && bottom + h + slack <= ymax[b];
        R_xlen_t wf, wl;
        row_run(ix, row, xmin[b] - margin - slack, xmax[b] + margin + slack,
                wf, wl);
        n_rows_wide++;
        // the measured ranges, 1-based and inclusive
        R_xlen_t m_from[2] = {wf, 0}, m_to[2] = {wl, -1};
        if (interior) {
          n_inner++;
          R_xlen_t nf, nl;
          row_run(ix, row, xmin[b] - margin + slack, xmax[b] + margin - slack,
                  nf, nl);
          R_xlen_t run = nl - nf + 1;
          if (run < 0) run = 0;
          cnt[b] += static_cast<int>(run);
          if (run > 0) {
            m_to[0] = nf - 1;
            m_from[1] = nl + 1;
            m_to[1] = wl;
          }
        }
        for (int s = 0; s < 2; s++) {
          for (R_xlen_t pos = m_from[s]; pos <= m_to[s]; pos++) {
            int p = ix.order[pos - 1] - 1;
            n_points++;
            double dist = rect_point_dist1(xmin[b], ymin[b], xmax[b], ymax[b],
                                           px[p], py[p]);
            if (dist < margin) cnt[b]++;
          }
        }
      }
    }
  }
  double work = 2 * n_rows_wide + 2 * n_inner + n_points;
  return cpp11::writable::list(
      {"counts"_nm = cpp11::writable::integers(cnt.begin(), cnt.end()),
       "work"_nm = work});
}

// row_segment_counts(): the number of indexed points within `margin` of
// each segment, with the work label_row_run() and the distances count.
[[cpp11::register]]
cpp11::list lk_row_segment_counts(cpp11::doubles key, cpp11::integers order,
                                  double row0, double n_rows, double span,
                                  double x0_, double height,
                                  cpp11::doubles x0, cpp11::doubles y0,
                                  cpp11::doubles x1, cpp11::doubles y1,
                                  double margin, cpp11::doubles px,
                                  cpp11::doubles py, double slack) {
  row_index ix{key, order, row0, n_rows, span, x0_, height};
  R_xlen_t n = x0.size();
  std::vector<int> cnt(n, 0);
  double n_rows_run = 0, n_points = 0;
  if (n > 0 && key.size() > 0) {
    double h = ix.height;
    for (R_xlen_t s = 0; s < n; s++) {
      double lo = r_pmin(y0[s], y1[s]) - margin - slack;
      double hi = r_pmax(y0[s], y1[s]) + margin + slack;
      double from = r_pmax(std::floor(lo / h) - ix.row0, 0);
      double to = r_pmin(std::floor(hi / h) - ix.row0, ix.n_rows - 1);
      R_xlen_t nr = whole_count(to - from + 1);
      for (R_xlen_t r = 0; r < nr; r++) {
        double row = from + static_cast<double>(r + 1) - 1;
        double bottom = (row + ix.row0) * h;
        double slab_lo = bottom - margin - slack;
        double slab_hi = bottom + h + margin + slack;
        double dy = y1[s] - y0[s];
        bool flat = dy == 0;
        double t_a = (slab_lo - y0[s]) / dy;
        double t_b = (slab_hi - y0[s]) / dy;
        double t_from = r_pmax(r_pmin(t_a, t_b), 0);
        double t_to = r_pmin(r_pmax(t_a, t_b), 1);
        if (flat) {
          t_from = 0;
          t_to = 1;
        }
        double dx = x1[s] - x0[s];
        double x_a = x0[s] + t_from * dx;
        double x_b = x0[s] + t_to * dx;
        double run_lo = r_pmin(x_a, x_b) - margin - slack;
        double run_hi = r_pmax(x_a, x_b) + margin + slack;
        if (t_from > t_to) run_lo = R_PosInf;
        R_xlen_t first, last;
        row_run(ix, row, run_lo, run_hi, first, last);
        n_rows_run++;
        for (R_xlen_t pos = first; pos <= last; pos++) {
          int p = ix.order[pos - 1] - 1;
          n_points++;
          double dist =
              dist_to_edge1(px[p], py[p], x0[s], y0[s], x1[s], y1[s]);
          if (dist < margin) cnt[s]++;
        }
      }
    }
  }
  double work = 2 * n_rows_run + n_points;
  return cpp11::writable::list(
      {"counts"_nm = cpp11::writable::integers(cnt.begin(), cnt.end()),
       "work"_nm = work});
}

// score_candidates() and tiered_score() of one label.
[[cpp11::register]]
cpp11::list lk_score_candidates(cpp11::doubles within_static,
                                cpp11::integers crossings,
                                cpp11::doubles band_static,
                                cpp11::logicals violating_static,
                                cpp11::doubles hard_static,
                                cpp11::doubles overlap, double box_cost,
                                double crossing_band, double label_weight) {
  R_xlen_t n = within_static.size();
  cpp11::writable::doubles total(n), within(n), band(n);
  cpp11::writable::logicals violating(n);
  double max_within = R_NegInf;
  for (R_xlen_t i = 0; i < n; i++) {
    double w = within_static[i] + box_cost * static_cast<double>(crossings[i]);
    within[i] = w;
    if (std::isnan(w) || w > max_within) max_within = w;
    double b = band_static[i];
    if (crossings[i] > 0 && b < crossing_band) b = b + crossing_band;
    band[i] = b;
  }
  double m = max_within + 1;
  double max_soft = R_NegInf;
  for (R_xlen_t i = 0; i < n; i++) {
    double t = band[i] * m + within[i];
    total[i] = t;
    if (std::isnan(t) || t > max_soft) max_soft = t;
  }
  double lift = max_soft + 1;
  for (R_xlen_t i = 0; i < n; i++) {
    // an NA in `violating_static` counts as violating, as `||` treats it
    bool v = static_cast<int>(violating_static[i]) != 0 || overlap[i] > 0;
    violating[i] = cpp11::r_bool(v);
    if (v) {
      total[i] = total[i] + (lift + (hard_static[i] + label_weight * overlap[i]));
    }
  }
  return cpp11::writable::list({"total"_nm = total,
                                "violating"_nm = violating,
                                "within"_nm = within, "band"_nm = band,
                                "crossings"_nm = crossings});
}

// The tail of crossing_entries(): the leaders of one label whose direction
// falls in each queried angle range and whose far end reaches the box, kept
// when their bounding box meets the box and their distance to it is under
// `clearance`. `q` indexes `js` (1-based) for each range. Returns `k`, `j`
// and the work rect_segment_dist() counts.
[[cpp11::register]]
cpp11::list lk_crossing_pairs(
    cpp11::integers ray_k, cpp11::doubles ray_angle,
    cpp11::doubles ray_length, cpp11::doubles from, cpp11::doubles to,
    cpp11::integers q, cpp11::doubles reach, cpp11::integers js,
    cpp11::doubles bxmin, cpp11::doubles bxmax, cpp11::doubles bymin,
    cpp11::doubles bymax, cpp11::doubles box_xmin, cpp11::doubles box_ymin,
    cpp11::doubles box_xmax, cpp11::doubles box_ymax, cpp11::doubles x0,
    cpp11::doubles y0, cpp11::doubles x1, cpp11::doubles y1,
    double clearance) {
  R_xlen_t n_q = q.size();
  double n_tested = 0;
  std::vector<int> hk, hj;
  for (R_xlen_t r = 0; r < n_q; r++) {
    R_xlen_t first = count_below(ray_angle, from[r]) + 1;
    R_xlen_t last = count_at_or_below(ray_angle, to[r]);
    int jq = q[r] - 1;
    int j = js[jq] - 1;
    double X0 = box_xmin[j], Y0 = box_ymin[j], X1 = box_xmax[j],
           Y1 = box_ymax[j];
    for (R_xlen_t pos = first; pos <= last; pos++) {
      if (!(ray_length[pos - 1] >= reach[jq])) continue;
      int k = ray_k[pos - 1] - 1;
      if (!(bxmin[k] <= X1 && bxmax[k] >= X0 && bymin[k] <= Y1 &&
            bymax[k] >= Y0))
        continue;
      n_tested++;
      double dist = 0;
      if (!segment_meets_rect(X0, Y0, X1, Y1, x0[k], y0[k], x1[k], y1[k])) {
        dist = segment_rect_gap(X0, Y0, X1, Y1, x0[k], y0[k], x1[k], y1[k]);
      }
      if (dist < clearance) {
        hk.push_back(k + 1);
        hj.push_back(j + 1);
      }
    }
  }
  return cpp11::writable::list(
      {"k"_nm = cpp11::writable::integers(hk.begin(), hk.end()),
       "j"_nm = cpp11::writable::integers(hj.begin(), hj.end()),
       "work"_nm = 7 * n_tested});
}

// overlap_entries(): the candidates of one label whose box overlaps each
// placed box in `js`, with the area of each overlap. A candidate is paired
// with a box when its centre lies in a cell the box, grown by half the
// label's size, touches. Returns `k`, `j`, `area` and the work the cell walk
// and the areas count.
[[cpp11::register]]
cpp11::list lk_overlap_entries(
    cpp11::integers start, cpp11::integers order, double cell, double col0,
    double row0, double n_cols, double n_rows, cpp11::doubles cxmin,
    cpp11::doubles cymin, cpp11::doubles cxmax, cpp11::doubles cymax,
    double half_w, double half_h, cpp11::integers js, cpp11::doubles bxmin,
    cpp11::doubles bymin, cpp11::doubles bxmax, cpp11::doubles bymax) {
  R_xlen_t n_js = js.size();
  double work = 0, n_pairs = 0;
  std::vector<int> hk, hj;
  std::vector<double> ha;
  for (R_xlen_t b = 0; b < n_js; b++) {
    int j = js[b] - 1;
    double X0 = bxmin[j], Y0 = bymin[j], X1 = bxmax[j], Y1 = bymax[j];
    cell_span s = touched_cells(X0 - half_w, Y0 - half_h, X1 + half_w,
                                Y1 + half_h, cell, col0, row0, n_cols, n_rows);
    double cells = s.n_col * s.n_row;
    work += cells;
    R_xlen_t n_cell = whole_count(cells);
    for (R_xlen_t k = 0; k < n_cell; k++) {
      R_xlen_t c = span_cell(s, k, n_rows);
      for (R_xlen_t pos = start[c]; pos < start[c + 1]; pos++) {
        int p = order[pos] - 1;
        n_pairs++;
        double w = r_pmax(0, r_pmin(cxmax[p], X1) - r_pmax(cxmin[p], X0));
        double h = r_pmax(0, r_pmin(cymax[p], Y1) - r_pmax(cymin[p], Y0));
        double area = w * h;
        if (area > 0) {
          hk.push_back(p + 1);
          hj.push_back(j + 1);
          ha.push_back(area);
        }
      }
    }
  }
  return cpp11::writable::list(
      {"k"_nm = cpp11::writable::integers(hk.begin(), hk.end()),
       "j"_nm = cpp11::writable::integers(hj.begin(), hj.end()),
       "area"_nm = cpp11::writable::doubles(ha.begin(), ha.end()),
       "work"_nm = work + n_pairs});
}

// The entries of one label kept through a refresh: those of the boxes that
// did not move, followed by the new ones.
[[cpp11::register]]
cpp11::list lk_refresh_entries(cpp11::integers ov_k, cpp11::integers ov_j,
                               cpp11::doubles ov_area, cpp11::integers cr_k,
                               cpp11::integers cr_j, cpp11::logicals moved,
                               cpp11::integers new_ov_k,
                               cpp11::integers new_ov_j,
                               cpp11::doubles new_ov_area,
                               cpp11::integers new_cr_k,
                               cpp11::integers new_cr_j) {
  // an NA in `moved` counts as moved
  auto kept = [&](int j) { return static_cast<int>(moved[j - 1]) == 0; };
  R_xlen_t n_ov = ov_k.size(), n_cr = cr_k.size();
  R_xlen_t n_new_ov = new_ov_k.size(), n_new_cr = new_cr_k.size();
  R_xlen_t keep_ov = 0, keep_cr = 0;
  for (R_xlen_t e = 0; e < n_ov; e++) keep_ov += kept(ov_j[e]);
  for (R_xlen_t e = 0; e < n_cr; e++) keep_cr += kept(cr_j[e]);
  cpp11::writable::integers rk(keep_ov + n_new_ov), rj(keep_ov + n_new_ov);
  cpp11::writable::doubles ra(keep_ov + n_new_ov);
  cpp11::writable::integers rck(keep_cr + n_new_cr), rcj(keep_cr + n_new_cr);
  R_xlen_t at = 0;
  for (R_xlen_t e = 0; e < n_ov; e++) {
    if (!kept(ov_j[e])) continue;
    rk[at] = ov_k[e];
    rj[at] = ov_j[e];
    ra[at] = ov_area[e];
    at++;
  }
  for (R_xlen_t e = 0; e < n_new_ov; e++) {
    rk[at] = new_ov_k[e];
    rj[at] = new_ov_j[e];
    ra[at] = new_ov_area[e];
    at++;
  }
  at = 0;
  for (R_xlen_t e = 0; e < n_cr; e++) {
    if (!kept(cr_j[e])) continue;
    rck[at] = cr_k[e];
    rcj[at] = cr_j[e];
    at++;
  }
  for (R_xlen_t e = 0; e < n_new_cr; e++) {
    rck[at] = new_cr_k[e];
    rcj[at] = new_cr_j[e];
    at++;
  }
  return cpp11::writable::list({"ov_k"_nm = rk, "ov_j"_nm = rj,
                                "ov_area"_nm = ra, "cr_k"_nm = rck,
                                "cr_j"_nm = rcj});
}
