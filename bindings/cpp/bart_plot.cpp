#include "bart_core.h"

#include "bart_plot.hpp"

#include "bart_font.h"
#include "bart_internal.hpp"
#include "bart_math.h"
#include "bart_parallel.h"
#include "bart_summaries.h"

#include <algorithm>
#include <array>
#include <cmath>
#include <cstdio>
#include <initializer_list>
#include <memory>
#include <numeric>
#include <sstream>

namespace bart {
namespace plot {

namespace {

void require(bool ok, const std::string& message) {
  if (!ok) {
    throw std::invalid_argument(message);
  }
}

// R's colors
constexpr std::uint32_t BLACK = 0x000000, WHITE = 0xFFFFFF, BLUE = 0x0000FF, RED = 0xFF0000, GRAY = 0xBEBEBE, GREY = 0xBEBEBE,
                        GRAY54 = 0x8A8A8A, GRAY70 = 0xB3B3B3, GRAY87 = 0xDEDEDE, DARKBLUE = 0x00008B, DARKGREEN = 0x006400,
                        FORESTGREEN = 0x228B22, BROWN_ERRORBAR = 0x966363;  // rgb(0.59, 0.39, 0.39)
// of the chains (R draws random dark colors; these are fixed)
constexpr std::uint32_t CHAINS[] = {0x1B9E77, 0xD95F02, 0x7570B3, 0xE7298A, 0x66A61E, 0xE6AB02, 0xA6761D, 0x666666};

std::uint32_t chain_color(int c) { return CHAINS[c % (sizeof CHAINS / sizeof CHAINS[0])]; }

// R's round(x, digits) printed as paste() prints it
std::string rounded(double x, int digits) {
  if (!std::isfinite(x)) {
    return std::isnan(x) ? "NA" : (x > 0 ? "Inf" : "-Inf");
  }
  const double f = std::pow(10.0, digits);
  double r = std::nearbyint(x * f) / f;
  if (r == 0) {
    r = 0;  // no "-0"
  }
  char text[64];
  std::snprintf(text, sizeof text, "%.15g", r);
  return text;
}

double quantile(std::vector<double> values, double p) {
  values.erase(std::remove_if(values.begin(), values.end(), [](double v) { return std::isnan(v); }), values.end());
  return values.empty() ? NaN : quantile_type7(values, p);
}

// the mean of the numbers that are not NaN (NaN if none), by the engine's reduce_matrix: as R's averages, bit for bit
double mean_of(const std::vector<double>& v) {
  return v.empty() ? NaN : reduce_matrix(v.data(), static_cast<int>(v.size()), 1, false, true, true)[0];
}

double sd_of(const double* v, int n) {
  if (n < 2) {
    return NaN;
  }
  double mean = 0;
  for (int i = 0; i < n; i++) {
    mean += v[i];
  }
  mean /= n;
  double ss = 0;
  for (int i = 0; i < n; i++) {
    ss += (v[i] - mean) * (v[i] - mean);
  }
  return std::sqrt(ss / (n - 1));
}

Layer points(std::vector<double> x, std::vector<double> y, std::uint32_t color, double size = 1.5, double alpha = 1, Shape shape = Shape::circle) {
  Layer l;
  l.kind = Layer::Kind::points;
  l.x = std::move(x);
  l.y = std::move(y);
  l.color = color;
  l.size = size;
  l.alpha = alpha;
  l.shape = shape;
  return l;
}

Layer line(std::vector<double> x, std::vector<double> y, std::uint32_t color, double width = 0.5, double alpha = 1) {
  Layer l;
  l.kind = Layer::Kind::line;
  l.x = std::move(x);
  l.y = std::move(y);
  l.color = color;
  l.size = width;
  l.alpha = alpha;
  return l;
}

Layer hlines(std::vector<double> y, std::uint32_t color, double width = 0.5) {
  Layer l;
  l.kind = Layer::Kind::hlines;
  l.y = std::move(y);
  l.color = color;
  l.size = width;
  return l;
}

Layer vlines(std::vector<double> x, std::uint32_t color, double width = 0.5) {
  Layer l;
  l.kind = Layer::Kind::vlines;
  l.x = std::move(x);
  l.color = color;
  l.size = width;
  return l;
}

Layer abline(double intercept, double slope, bool dashed) {
  Layer l;
  l.kind = Layer::Kind::abline;
  l.intercept = intercept;
  l.slope = slope;
  l.dashed = dashed;
  return l;
}

Layer errorbars(std::vector<double> x, std::vector<double> lower, std::vector<double> upper, std::uint32_t color, double cap, double width) {
  Layer l;
  l.kind = Layer::Kind::errorbars;
  l.x = std::move(x);
  l.y = std::move(lower);
  l.y_end = std::move(upper);
  l.color = color;
  l.bar_width = cap;
  l.size = width;
  return l;
}

// geom_histogram(): bins of the given width with a bin centered at center; counts as bars
Layer histogram(const std::vector<double>& values, double width, double center, std::uint32_t fill, std::uint32_t outline, double outline_width) {
  double lo = INFINITY, hi = -INFINITY;
  for (double v : values) {
    if (std::isfinite(v)) {
      lo = std::min(lo, v);
      hi = std::max(hi, v);
    }
  }
  Layer l;
  l.kind = Layer::Kind::bars;
  l.fill = fill;
  l.color = outline;
  l.outline = true;
  l.size = outline_width;
  l.bar_width = width;
  if (!(lo <= hi) || !(width > 0)) {
    return l;
  }
  const double boundary = center - width / 2;
  // bins (boundary + k width, boundary + (k + 1) width], the first closed on the left, as ggplot2
  const double first = std::floor((lo - boundary) / width), last = std::ceil((hi - boundary) / width);
  const int num_bins = std::max(1, static_cast<int>(last - first));
  std::vector<double> counts(num_bins, 0);
  for (double v : values) {
    if (std::isfinite(v)) {
      int b = static_cast<int>(std::ceil((v - boundary) / width - 1e-9) - 1 - first);
      b = std::clamp(b, 0, num_bins - 1);
      counts[b]++;
    }
  }
  for (int b = 0; b < num_bins; b++) {
    l.x.push_back(boundary + (first + b + 0.5) * width);
    l.y.push_back(counts[b]);
  }
  return l;
}

// a bar chart of the largest values with error bars of 1.96 standard errors, as investigate_var_importance() and interaction_investigator() draw it
Figure bars_with_errors(const std::vector<std::string>& names, const std::vector<double>& mean, const std::vector<double>& sd, int num_replicates,
                        int num_plot, const std::string& y_label) {
  std::vector<int> order(names.size());
  std::iota(order.begin(), order.end(), 0);
  std::stable_sort(order.begin(), order.end(), [&](int a, int b) {
    const double x = std::isnan(mean[a]) ? -INFINITY : mean[a], z = std::isnan(mean[b]) ? -INFINITY : mean[b];
    return x > z;
  });
  if (num_plot > 0) {  // 0 or less: all
    order.resize(std::min<std::size_t>(order.size(), static_cast<std::size_t>(num_plot)));
  }
  Panel p;
  p.y_label = y_label;
  Layer bars;
  bars.kind = Layer::Kind::bars;
  bars.fill = GRAY;
  std::vector<double> x, lower, upper;
  const bool with_errors = !order.empty() && !std::isnan(sd[order[0]]);
  double top = 0;
  for (std::size_t i = 0; i < order.size(); i++) {
    const int j = order[i];
    p.categories.push_back(names[j]);
    bars.x.push_back(static_cast<double>(i) + 1);
    bars.y.push_back(mean[j]);
    const double moe = with_errors ? 1.96 * sd[j] / std::sqrt(static_cast<double>(num_replicates)) : 0;
    x.push_back(static_cast<double>(i) + 1);
    lower.push_back(mean[j] - moe);
    upper.push_back(mean[j] + moe);
    if (std::isfinite(mean[j] + moe)) {
      top = std::max(top, mean[j] + moe);
    }
  }
  p.layers.push_back(bars);
  if (with_errors) {
    p.layers.push_back(errorbars(x, lower, upper, BROWN_ERRORBAR, 0.2, 0.6));
  }
  p.y_min = 0;
  p.y_max = top;
  return {{p}};
}

// ---------------------------------------------------------------------------------------------------------------------------------------
// The description as JSON

class Json {
 public:
  void raw(const std::string& s) { out_ << s; }
  void text(const std::string& s) {
    out_ << '"';
    for (unsigned char c : s) {
      if (c == '"' || c == '\\') {
        out_ << '\\' << c;
      } else if (c == '\n') {
        out_ << "\\n";
      } else if (c < 0x20) {
        char e[8];
        std::snprintf(e, sizeof e, "\\u%04x", c);
        out_ << e;
      } else {
        out_ << c;
      }
    }
    out_ << '"';
  }
  void number(double v) {
    if (!std::isfinite(v)) {
      out_ << "null";
      return;
    }
    char t[32];
    std::snprintf(t, sizeof t, "%.17g", v);
    out_ << t;
  }
  void numbers(const std::vector<double>& v) {
    out_ << '[';
    for (std::size_t i = 0; i < v.size(); i++) {
      if (i > 0) {
        out_ << ',';
      }
      number(v[i]);
    }
    out_ << ']';
  }
  void color(std::uint32_t c) {
    char t[16];
    std::snprintf(t, sizeof t, "\"#%06X\"", c & 0xFFFFFF);
    out_ << t;
  }
  std::string str() const { return out_.str(); }

 private:
  std::ostringstream out_;
};

const char* name_of(Shape s) {
  switch (s) {
    case Shape::open_circle:
      return "open_circle";
    case Shape::cross:
      return "cross";
    case Shape::star:
      return "star";
    case Shape::none:
      return "none";
    default:
      return "circle";
  }
}

const char* name_of(Layer::Kind k) {
  switch (k) {
    case Layer::Kind::line:
      return "line";
    case Layer::Kind::hlines:
      return "hlines";
    case Layer::Kind::vlines:
      return "vlines";
    case Layer::Kind::abline:
      return "abline";
    case Layer::Kind::segments:
      return "segments";
    case Layer::Kind::bars:
      return "bars";
    case Layer::Kind::errorbars:
      return "errorbars";
    case Layer::Kind::ribbon:
      return "ribbon";
    case Layer::Kind::texts:
      return "texts";
    default:
      return "points";
  }
}

// ---------------------------------------------------------------------------------------------------------------------------------------
// Drawing

struct Rect {
  double x0, y0, x1, y1;
};

class Canvas {
 public:
  Canvas(int w, int h) : w_(w), h_(h), rgb_(static_cast<std::size_t>(w) * h * 3, 1.0f) { clip_ = {0, 0, double(w), double(h)}; }
  void clip(Rect r) { clip_ = {std::max(0.0, r.x0), std::max(0.0, r.y0), std::min<double>(w_, r.x1), std::min<double>(h_, r.y1)}; }
  void no_clip() { clip_ = {0, 0, double(w_), double(h_)}; }

  void blend(int x, int y, std::uint32_t color, double a) {
    if (a <= 0 || x < clip_.x0 || y < clip_.y0 || x >= clip_.x1 || y >= clip_.y1) {
      return;
    }
    a = std::min(a, 1.0);
    float* p = &rgb_[(static_cast<std::size_t>(y) * w_ + x) * 3];
    const float c[3] = {((color >> 16) & 255) / 255.0f, ((color >> 8) & 255) / 255.0f, (color & 255) / 255.0f};
    for (int k = 0; k < 3; k++) {
      p[k] = static_cast<float>(p[k] * (1 - a) + c[k] * a);
    }
  }

  // with coverage of partly covered pixels at the edges
  void rect(Rect r, std::uint32_t color, double alpha = 1) {
    const double x0 = std::max(r.x0, clip_.x0), x1 = std::min(r.x1, clip_.x1), y0 = std::max(r.y0, clip_.y0), y1 = std::min(r.y1, clip_.y1);
    if (x0 >= x1 || y0 >= y1) {
      return;
    }
    for (int y = static_cast<int>(std::floor(y0)); y < std::ceil(y1); y++) {
      const double cy = std::min<double>(y + 1, y1) - std::max<double>(y, y0);
      for (int x = static_cast<int>(std::floor(x0)); x < std::ceil(x1); x++) {
        const double cx = std::min<double>(x + 1, x1) - std::max<double>(x, x0);
        blend(x, y, color, alpha * cx * cy);
      }
    }
  }

  // a line of the given width, with round ends; dash: lengths of on and off, 0 for a solid line
  // done: the length of the line before this segment, so that its dashes go on
  void segment(double x0, double y0, double x1, double y1, double width, std::uint32_t color, double alpha = 1, double dash = 0, double done = 0) {
    if (!std::isfinite(x0 + y0 + x1 + y1)) {
      return;
    }
    const double dx = x1 - x0, dy = y1 - y0, length = std::hypot(dx, dy), r = std::max(width, 0.6) / 2;
    const int bx0 = static_cast<int>(std::floor(std::min(x0, x1) - r - 1)), bx1 = static_cast<int>(std::ceil(std::max(x0, x1) + r + 1));
    const int by0 = static_cast<int>(std::floor(std::min(y0, y1) - r - 1)), by1 = static_cast<int>(std::ceil(std::max(y0, y1) + r + 1));
    const double opacity = std::min(1.0, width / 0.6) * alpha;
    for (int y = std::max(by0, static_cast<int>(clip_.y0)); y <= std::min(by1, static_cast<int>(clip_.y1)); y++) {
      for (int x = std::max(bx0, static_cast<int>(clip_.x0)); x <= std::min(bx1, static_cast<int>(clip_.x1)); x++) {
        const double px = x + 0.5 - x0, py = y + 0.5 - y0;
        const double t = length > 0 ? std::clamp((px * dx + py * dy) / (length * length), 0.0, 1.0) : 0;
        if (dash > 0 && std::fmod(done + t * length, 2 * dash) > dash) {
          continue;
        }
        const double d = std::hypot(px - t * dx, py - t * dy);
        blend(x, y, color, opacity * std::clamp(r + 0.5 - d, 0.0, 1.0));
      }
    }
  }

  void disc(double cx, double cy, double r, std::uint32_t color, double alpha) {
    for (int y = static_cast<int>(std::floor(cy - r - 1)); y <= std::ceil(cy + r + 1); y++) {
      for (int x = static_cast<int>(std::floor(cx - r - 1)); x <= std::ceil(cx + r + 1); x++) {
        blend(x, y, color, alpha * std::clamp(r + 0.5 - std::hypot(x + 0.5 - cx, y + 0.5 - cy), 0.0, 1.0));
      }
    }
  }

  void ring(double cx, double cy, double r, double width, std::uint32_t color, double alpha) {
    for (int y = static_cast<int>(std::floor(cy - r - width - 1)); y <= std::ceil(cy + r + width + 1); y++) {
      for (int x = static_cast<int>(std::floor(cx - r - width - 1)); x <= std::ceil(cx + r + width + 1); x++) {
        const double d = std::abs(std::hypot(x + 0.5 - cx, y + 0.5 - cy) - r);
        blend(x, y, color, alpha * std::clamp(width / 2 + 0.5 - d, 0.0, 1.0));
      }
    }
  }

  void mark(double cx, double cy, Shape shape, double diameter, std::uint32_t color, double alpha) {
    const double r = diameter / 2, w = std::max(1.0, diameter / 5);
    switch (shape) {
      case Shape::circle:
        disc(cx, cy, r, color, alpha);
        break;
      case Shape::open_circle:
        ring(cx, cy, r - w / 2, w, color, alpha);
        break;
      case Shape::star:
        segment(cx - r, cy, cx + r, cy, w, color, alpha);
        segment(cx, cy - r, cx, cy + r, w, color, alpha);
        [[fallthrough]];
      case Shape::cross: {
        const double d = r * 0.75;
        segment(cx - d, cy - d, cx + d, cy + d, w, color, alpha);
        segment(cx - d, cy + d, cx + d, cy - d, w, color, alpha);
        break;
      }
      case Shape::none:
        break;
    }
  }

  // the font size nearest to these pixels
  static const font::Size& size_of(double pixels) {
    int best = 0;
    for (int s = 1; s < font::NUM_SIZES; s++) {
      if (std::abs(font::SIZES[s].pixels - pixels) < std::abs(font::SIZES[best].pixels - pixels)) {
        best = s;
      }
    }
    return font::SIZES[best];
  }
  static const font::Glyph& glyph(const font::Size& f, char c) {
    const unsigned char u = static_cast<unsigned char>(c);
    return f.glyphs[(u >= 32 && u <= 126 ? u : '?') - 32];
  }
  static double width_of(const std::string& s, const font::Size& f) {
    double w = 0;
    for (char c : s) {
      w += glyph(f, c).advance;
    }
    return w;
  }

  // one line of text. Not turned: (x, y) is the left end of its top, the text runs right. Turned: the text runs up from (x, y), its top
  // to the left.
  void text(double x, double y, const std::string& s, const font::Size& f, std::uint32_t color, bool turned = false) {
    double pen = 0;
    for (char c : s) {
      const font::Glyph& g = glyph(f, c);
      for (int gy = 0; gy < g.height; gy++) {
        for (int gx = 0; gx < g.width; gx++) {
          const double a = font::COVERAGE[g.offset + gy * g.width + gx] / 255.0;
          if (a <= 0) {
            continue;
          }
          const double ax = pen + g.left + gx, ay = g.top + gy;  // in the text's own frame
          if (turned) {
            blend(static_cast<int>(std::lround(x + ay)), static_cast<int>(std::lround(y - ax - 1)), color, a);
          } else {
            blend(static_cast<int>(std::lround(x + ax)), static_cast<int>(std::lround(y + ay)), color, a);
          }
        }
      }
      pen += g.advance;
    }
  }

  std::vector<std::uint8_t> rgba() const {
    std::vector<std::uint8_t> out(static_cast<std::size_t>(w_) * h_ * 4);
    for (std::size_t i = 0; i < static_cast<std::size_t>(w_) * h_; i++) {
      for (int k = 0; k < 3; k++) {
        out[i * 4 + k] = static_cast<std::uint8_t>(std::lround(std::clamp(rgb_[i * 3 + k], 0.0f, 1.0f) * 255));
      }
      out[i * 4 + 3] = 255;
    }
    return out;
  }

 private:
  int w_, h_;
  std::vector<float> rgb_;
  Rect clip_;
};

std::vector<std::string> lines_of(const std::string& s) {
  std::vector<std::string> out;
  if (s.empty()) {
    return out;
  }
  std::string::size_type start = 0, end;
  while ((end = s.find('\n', start)) != std::string::npos) {
    out.push_back(s.substr(start, end - start));
    start = end + 1;
  }
  out.push_back(s.substr(start));
  return out;
}

// The lines of s, each broken further at spaces so that no line is wider than width in the font (a word wider than that stays whole)
std::vector<std::string> wrapped_lines(const std::string& s, double width, const font::Size& f) {
  std::vector<std::string> out;
  for (const std::string& line : lines_of(s)) {
    std::string current;
    std::string::size_type start = 0;
    while (start <= line.size()) {
      std::string::size_type end = line.find(' ', start);
      if (end == std::string::npos) {
        end = line.size();
      }
      const std::string word = line.substr(start, end - start);
      const std::string longer = current.empty() ? word : current + " " + word;
      if (!current.empty() && Canvas::width_of(longer, f) > width) {
        out.push_back(current);
        current = word;
      } else {
        current = longer;
      }
      start = end + 1;
    }
    out.push_back(current);
  }
  return out;
}

// R's pretty(): about n round values that cover [lo, hi]
std::vector<double> pretty(double lo, double hi, int n = 5) {
  if (!(hi > lo)) {
    return {lo};
  }
  const double cell = (hi - lo) / n, base = std::pow(10.0, std::floor(std::log10(cell)));
  double unit = base;
  for (double u : {1.0, 2.0, 5.0, 10.0}) {
    unit = u * base;
    if (u * base >= cell / 1.5 && (u == 10.0 || 2 * u * base > cell * 1.5 || u == 5.0)) {
      // R's preference: the smallest unit whose cells are not too small
      if (unit * 1.5 >= cell || u == 10.0) {
        break;
      }
    }
  }
  std::vector<double> ticks;
  for (double t = std::ceil(lo / unit - 1e-9) * unit; t <= hi + unit * 1e-9; t += unit) {
    ticks.push_back(std::abs(t) < unit * 1e-9 ? 0 : t);
  }
  return ticks;
}

std::string tick_label(double v, double step) {
  int decimals = 0;
  if (step > 0) {
    decimals = std::max(0, static_cast<int>(-std::floor(std::log10(step) + 1e-9)));
    // 2.5 needs one decimal although the step is 2.5
    for (int d = decimals; d < decimals + 3; d++) {
      const double f = std::pow(10.0, d);
      if (std::abs(step * f - std::nearbyint(step * f)) < 1e-6) {
        decimals = d;
        break;
      }
    }
  }
  char t[64];
  std::snprintf(t, sizeof t, "%.*f", decimals, std::abs(v) < 1e-12 ? 0.0 : v);
  return t;
}

struct Range {
  double lo = INFINITY, hi = -INFINITY;
  void add(double v) {
    if (std::isfinite(v)) {
      lo = std::min(lo, v);
      hi = std::max(hi, v);
    }
  }
  void add(const std::vector<double>& v) {
    for (double x : v) {
      add(x);
    }
  }
  bool ok() const { return lo <= hi; }
};

// the limits of a panel's axes, with ggplot2's 5% on either side (a discrete x axis: 0.6 beyond its first and last category)
void limits_of(const Panel& p, double& x0, double& x1, double& y0, double& y1) {
  Range x, y;
  for (const Layer& l : p.layers) {
    switch (l.kind) {
      case Layer::Kind::hlines:
        y.add(l.y);
        break;
      case Layer::Kind::vlines:
        x.add(l.x);
        break;
      case Layer::Kind::abline:
        break;
      case Layer::Kind::bars:
        for (std::size_t i = 0; i < l.x.size(); i++) {
          x.add(l.x[i] - l.bar_width / 2);
          x.add(l.x[i] + l.bar_width / 2);
        }
        y.add(0);
        y.add(l.y);
        break;
      default:
        x.add(l.x);
        x.add(l.x_end);
        y.add(l.y);
        y.add(l.y_end);
    }
  }
  if (!std::isnan(p.x_min)) {
    x.lo = p.x_min;
  }
  if (!std::isnan(p.x_max)) {
    x.hi = p.x_max;
  }
  if (!std::isnan(p.y_min)) {
    y.lo = p.y_min;
  }
  if (!std::isnan(p.y_max)) {
    y.hi = p.y_max;
  }
  if (!x.ok()) {
    x.lo = 0, x.hi = 1;
  }
  if (!y.ok()) {
    y.lo = 0, y.hi = 1;
  }
  if (!p.y_categories.empty()) {
    y.lo = 1, y.hi = static_cast<double>(p.y_categories.size());
  }
  if (!p.categories.empty()) {
    x0 = 0.4;
    x1 = static_cast<double>(p.categories.size()) + 0.6;
  } else {
    const double d = x.hi > x.lo ? (x.hi - x.lo) * 0.05 : std::max(std::abs(x.lo), 1.0) * 0.05;
    x0 = x.lo - d;
    x1 = x.hi + d;
  }
  const double d = y.hi > y.lo ? (y.hi - y.lo) * 0.05 : std::max(std::abs(y.lo), 1.0) * 0.05;
  y0 = y.lo - (p.y_categories.empty() ? d : 0.6);
  y1 = y.hi + (p.y_categories.empty() ? d : 0.6);
}

constexpr std::uint32_t PANEL_GRAY = 0xEBEBEB, GRID_MINIMAL = 0xEBEBEB, AXIS_TEXT = 0x4D4D4D, TICK = 0x333333;

void draw_panel(Canvas& c, const Panel& p, Rect area, double s) {
  const double mm = 96 / 25.4 * s;  // pixels per mm
  const font::Size& title_font = Canvas::size_of(17.6 * s);
  const font::Size& subtitle_font = Canvas::size_of(14.7 * s * 0.9);
  const font::Size& label_font = Canvas::size_of(14.7 * s);
  const font::Size& tick_font = Canvas::size_of(11.7 * s);
  const double gap = 5.5 * s;
  double x0, x1, y0, y1;
  limits_of(p, x0, x1, y0, y1);
  std::vector<double> y_ticks;
  if (p.y_categories.empty()) {
    y_ticks = pretty(y0, y1);
  } else {
    for (std::size_t i = 1; i <= p.y_categories.size(); i++) {
      y_ticks.push_back(static_cast<double>(i));
    }
  }
  const double y_step = y_ticks.size() > 1 ? y_ticks[1] - y_ticks[0] : 0;
  std::vector<double> x_ticks;
  double x_step = 0;
  if (p.categories.empty()) {
    x_ticks = pretty(x0, x1);
    x_step = x_ticks.size() > 1 ? x_ticks[1] - x_ticks[0] : 0;
  }

  // the lines of the label of the y axis at a tick
  const auto y_tick_lines = [&](double t) {
    if (!p.y_categories.empty()) {  // at most 45% of the width
      return wrapped_lines(p.y_categories[static_cast<std::size_t>(t) - 1], 0.45 * (area.x1 - area.x0), tick_font);
    }
    return std::vector<std::string>{tick_label(p.y_absolute ? std::abs(t) : t, y_step)};
  };

  // the space for the texts around the panel
  double top = area.y0 + gap;
  for (const std::string& line : lines_of(p.title)) {
    c.text(area.x0 + gap, top, line, title_font, BLACK);
    top += title_font.ascent + title_font.descent;
  }
  for (const std::string& line : lines_of(p.subtitle)) {
    c.text(area.x0 + gap, top, line, subtitle_font, BLACK);
    top += subtitle_font.ascent + subtitle_font.descent;
  }
  if (!p.title.empty() || !p.subtitle.empty()) {
    top += gap;
  }
  double y_tick_width = 0;
  for (double t : y_ticks) {
    if (t >= y0 && t <= y1) {
      for (const std::string& line : y_tick_lines(t)) {
        y_tick_width = std::max(y_tick_width, Canvas::width_of(line, tick_font));
      }
    }
  }
  const double label_height = label_font.ascent + label_font.descent, tick_height = tick_font.ascent + tick_font.descent;
  double bottom_text = 2.75 * s + 2 * s;
  if (p.categories.empty()) {
    bottom_text += tick_height;
  } else {
    double longest = 0;
    for (const std::string& name : p.categories) {
      longest = std::max(longest, Canvas::width_of(name, tick_font));
    }
    bottom_text += longest;
  }
  bottom_text += p.x_label.empty() ? 0 : gap + label_height * lines_of(p.x_label).size();
  // the y label runs along the panel: wrapped to the panel's height, so that a long one does not reach into the title and subtitle above
  const std::vector<std::string> y_label_lines = wrapped_lines(p.y_label, (area.y1 - gap - bottom_text) - top, label_font);
  const double left = area.x0 + gap + (y_label_lines.empty() ? 0 : label_height * y_label_lines.size() + gap) + y_tick_width + 2.75 * s + 2 * s;
  double legend_width = 0;
  if (!p.legend.labels.empty()) {
    legend_width = Canvas::width_of(p.legend.title, label_font);
    for (const std::string& l : p.legend.labels) {
      legend_width = std::max(legend_width, 17.3 * s + 5.5 * s + Canvas::width_of(l, tick_font));
    }
    legend_width += 2 * gap;
  }
  const Rect panel{left, top, area.x1 - gap - legend_width, area.y1 - gap - bottom_text};
  if (panel.x1 - panel.x0 < 10 || panel.y1 - panel.y0 < 10) {
    return;  // too small to draw
  }
  const auto X = [&](double v) { return panel.x0 + (v - x0) / (x1 - x0) * (panel.x1 - panel.x0); };
  const auto Y = [&](double v) { return panel.y1 - (v - y0) / (y1 - y0) * (panel.y1 - panel.y0); };

  // background and grid
  if (!p.minimal) {
    c.rect(panel, PANEL_GRAY);
  }
  const std::uint32_t grid = p.minimal ? GRID_MINIMAL : WHITE;
  for (std::size_t i = 0; p.y_categories.empty() && i + 1 < y_ticks.size(); i++) {
    const double m = (y_ticks[i] + y_ticks[i + 1]) / 2;
    if (m > y0 && m < y1) {
      c.segment(panel.x0, Y(m), panel.x1, Y(m), 0.25 * mm, grid, p.minimal ? 0.6 : 1);
    }
  }
  for (std::size_t i = 0; i + 1 < x_ticks.size(); i++) {
    const double m = (x_ticks[i] + x_ticks[i + 1]) / 2;
    if (m > x0 && m < x1) {
      c.segment(X(m), panel.y0, X(m), panel.y1, 0.25 * mm, grid, p.minimal ? 0.6 : 1);
    }
  }
  for (double t : y_ticks) {
    if (t >= y0 && t <= y1) {
      c.segment(panel.x0, Y(t), panel.x1, Y(t), 0.5 * mm, grid);
    }
  }
  if (p.categories.empty()) {
    for (double t : x_ticks) {
      if (t >= x0 && t <= x1) {
        c.segment(X(t), panel.y0, X(t), panel.y1, 0.5 * mm, grid);
      }
    }
  } else {
    for (std::size_t i = 1; i <= p.categories.size(); i++) {
      c.segment(X(double(i)), panel.y0, X(double(i)), panel.y1, 0.5 * mm, grid);
    }
  }

  // the layers, inside the panel
  c.clip(panel);
  for (const Layer& l : p.layers) {
    const double lw = l.size * mm;
    const double dash = l.dashed ? 4 * s : 0;
    double done = 0;  // the length of a line so far
    switch (l.kind) {
      case Layer::Kind::points:
        for (std::size_t i = 0; i < l.x.size() && i < l.y.size(); i++) {
          if (std::isfinite(l.x[i]) && std::isfinite(l.y[i])) {
            const Shape shape = i < l.shapes.size() ? l.shapes[i] : l.shape;
            const double diameter = l.size * mm * (shape == Shape::circle || shape == Shape::open_circle ? 1.0 : 1.1);
            c.mark(X(l.x[i]), Y(l.y[i]), shape, diameter, i < l.colors.size() ? l.colors[i] : l.color, l.alpha);
          }
        }
        break;
      case Layer::Kind::line:
        for (std::size_t i = 0; i + 1 < l.x.size() && i + 1 < l.y.size(); i++) {
          const double x0 = X(l.x[i]), y0 = Y(l.y[i]), x1 = X(l.x[i + 1]), y1 = Y(l.y[i + 1]);
          c.segment(x0, y0, x1, y1, lw, l.color, l.alpha, dash, done);
          done += std::isfinite(x0 + y0 + x1 + y1) ? std::hypot(x1 - x0, y1 - y0) : 0;
        }
        break;
      case Layer::Kind::hlines:
        for (double v : l.y) {
          c.segment(panel.x0, Y(v), panel.x1, Y(v), lw, l.color, l.alpha, dash);
        }
        break;
      case Layer::Kind::vlines:
        for (double v : l.x) {
          c.segment(X(v), panel.y0, X(v), panel.y1, lw, l.color, l.alpha, dash);
        }
        break;
      case Layer::Kind::abline:
        c.segment(X(x0), Y(l.intercept + l.slope * x0), X(x1), Y(l.intercept + l.slope * x1), lw, l.color, l.alpha, dash);
        break;
      case Layer::Kind::segments:
        for (std::size_t i = 0; i < l.x.size(); i++) {
          double ye = l.y_end[i];
          if (std::isinf(ye)) {
            ye = ye > 0 ? y1 : y0;  // to the edge
          }
          c.segment(X(l.x[i]), Y(l.y[i]), X(l.x_end[i]), Y(ye), lw, l.color, l.alpha, dash);
        }
        break;
      case Layer::Kind::bars:
        for (std::size_t i = 0; i < l.x.size(); i++) {
          if (!std::isfinite(l.y[i])) {
            continue;
          }
          Rect r{X(l.x[i] - l.bar_width / 2), Y(std::max(0.0, l.y[i])), X(l.x[i] + l.bar_width / 2), Y(std::min(0.0, l.y[i]))};
          c.rect(r, l.fill, l.alpha);
          if (l.outline && r.y1 - r.y0 > 0) {
            // centered on the edges, as ggplot2 draws it: half of the line inside the bar, at most a quarter of its width
            const double w = std::min(std::max(lw, 0.5) / 2, (r.x1 - r.x0) / 4);
            c.rect({r.x0, r.y0, r.x0 + w, r.y1}, l.color);
            c.rect({r.x1 - w, r.y0, r.x1, r.y1}, l.color);
            c.rect({r.x0, r.y0, r.x1, r.y0 + w}, l.color);
          }
        }
        break;
      case Layer::Kind::errorbars:
        for (std::size_t i = 0; i < l.x.size(); i++) {
          const double xm = X(l.x[i]), xa = X(l.x[i] - l.bar_width / 2), xb = X(l.x[i] + l.bar_width / 2);
          c.segment(xm, Y(l.y[i]), xm, Y(l.y_end[i]), lw, l.color, l.alpha);
          c.segment(xa, Y(l.y[i]), xb, Y(l.y[i]), lw, l.color, l.alpha);
          c.segment(xa, Y(l.y_end[i]), xb, Y(l.y_end[i]), lw, l.color, l.alpha);
        }
        break;
      case Layer::Kind::ribbon:
        // column by column between the two lines, which are interpolated linearly
        for (std::size_t i = 0; i + 1 < l.x.size(); i++) {
          const double xa = X(l.x[i]), xb = X(l.x[i + 1]);
          for (int px = static_cast<int>(std::floor(std::min(xa, xb))); px < std::ceil(std::max(xa, xb)); px++) {
            const double cover = std::min<double>(px + 1, std::max(xa, xb)) - std::max<double>(px, std::min(xa, xb));
            const double t = xb == xa ? 0 : std::clamp((px + 0.5 - xa) / (xb - xa), 0.0, 1.0);
            const double lo = Y(l.y[i] + t * (l.y[i + 1] - l.y[i])), hi = Y(l.y_end[i] + t * (l.y_end[i + 1] - l.y_end[i]));
            c.rect({double(px), std::min(lo, hi), double(px + 1), std::max(lo, hi)}, l.fill, l.alpha * cover);
          }
        }
        break;
      case Layer::Kind::texts: {
        const font::Size& f = Canvas::size_of(11.3 * s);  // ggplot2's size 3
        for (std::size_t i = 0; i < l.labels.size() && i < l.x.size(); i++) {
          if (std::isfinite(l.x[i]) && std::isfinite(l.y[i])) {
            c.text(X(l.x[i]) - Canvas::width_of(l.labels[i], f) / 2, Y(l.y[i]) - 1.4 * (f.ascent + f.descent), l.labels[i], f, l.color);
          }
        }
        break;
      }
    }
  }
  c.no_clip();

  // axes
  if (!p.minimal) {
    for (double t : y_ticks) {
      if (t >= y0 && t <= y1) {
        c.segment(panel.x0 - 2.75 * s, Y(t), panel.x0, Y(t), 0.5 * mm, TICK);
      }
    }
  }
  for (double t : y_ticks) {
    if (t >= y0 && t <= y1) {
      const std::vector<std::string> labels = y_tick_lines(t);
      double y = Y(t) - tick_height * static_cast<double>(labels.size()) / 2;
      for (const std::string& label : labels) {
        c.text(panel.x0 - 2.75 * s - 2 * s - Canvas::width_of(label, tick_font), y, label, tick_font, AXIS_TEXT);
        y += tick_height;
      }
    }
  }
  double below = panel.y1 + 2.75 * s + 2 * s;
  if (p.categories.empty()) {
    for (double t : x_ticks) {
      if (t >= x0 && t <= x1) {
        if (!p.minimal) {
          c.segment(X(t), panel.y1, X(t), panel.y1 + 2.75 * s, 0.5 * mm, TICK);
        }
        const std::string label = tick_label(t, x_step);
        c.text(X(t) - Canvas::width_of(label, tick_font) / 2, below, label, tick_font, AXIS_TEXT);
      }
    }
    below += tick_height;
  } else {
    double longest = 0;
    for (std::size_t i = 0; i < p.categories.size(); i++) {
      const double w = Canvas::width_of(p.categories[i], tick_font);
      longest = std::max(longest, w);
      if (!p.minimal) {
        c.segment(X(i + 1.0), panel.y1, X(i + 1.0), panel.y1 + 2.75 * s, 0.5 * mm, TICK);
      }
      // turned by 90 degrees, right-aligned to the axis
      c.text(X(i + 1.0) - tick_height / 2, below + w, p.categories[i], tick_font, AXIS_TEXT, true);
    }
    below += longest;
  }
  if (!p.x_label.empty()) {
    below += gap;
    for (const std::string& line : lines_of(p.x_label)) {
      c.text((panel.x0 + panel.x1) / 2 - Canvas::width_of(line, label_font) / 2, below, line, label_font, BLACK);
      below += label_height;
    }
  }
  if (!y_label_lines.empty()) {
    double x = area.x0 + gap;
    for (const std::string& line : y_label_lines) {
      c.text(x, (panel.y0 + panel.y1) / 2 + Canvas::width_of(line, label_font) / 2, line, label_font, BLACK, true);
      x += label_height;
    }
  }

  // legend, to the right, centered
  if (!p.legend.labels.empty()) {
    const double key = 17.3 * s;
    const double height = label_height + gap + key * p.legend.labels.size();
    double y = (panel.y0 + panel.y1) / 2 - height / 2;
    const double x = panel.x1 + 2 * gap;
    c.text(x, y, p.legend.title, label_font, BLACK);
    y += label_height + gap;
    for (std::size_t i = 0; i < p.legend.labels.size(); i++) {
      if (!p.minimal) {
        c.rect({x, y, x + key, y + key}, PANEL_GRAY);
      }
      const std::uint32_t color = i < p.legend.colors.size() ? p.legend.colors[i] : BLACK;
      if (p.legend.lines) {
        c.segment(x + 2 * s, y + key / 2, x + key - 2 * s, y + key / 2, 0.8 * mm, color, 1, i < p.legend.dashed.size() && p.legend.dashed[i] ? 4 * s : 0);
      }
      c.mark(x + key / 2, y + key / 2, i < p.legend.shapes.size() ? p.legend.shapes[i] : Shape::circle, 1.6 * mm, color, 1);
      c.text(x + key + 5.5 * s, y + key / 2 - tick_height / 2, p.legend.labels[i], tick_font, BLACK);
      y += key;
    }
  }
}

// ---------------------------------------------------------------------------------------------------------------------------------------
// PNG: the pixels in stored (uncompressed) deflate blocks, which every reader reads

std::uint32_t crc32(const std::uint8_t* data, std::size_t n, std::uint32_t crc = 0) {
  static const auto table = [] {
    std::array<std::uint32_t, 256> t{};
    for (std::uint32_t i = 0; i < 256; i++) {
      std::uint32_t c = i;
      for (int k = 0; k < 8; k++) {
        c = c & 1 ? 0xEDB88320u ^ (c >> 1) : c >> 1;
      }
      t[i] = c;
    }
    return t;
  }();
  crc = ~crc;
  for (std::size_t i = 0; i < n; i++) {
    crc = table[(crc ^ data[i]) & 255] ^ (crc >> 8);
  }
  return ~crc;
}

void put32(std::vector<std::uint8_t>& out, std::uint32_t v) {
  for (int b = 3; b >= 0; b--) {
    out.push_back(static_cast<std::uint8_t>((v >> (8 * b)) & 255));
  }
}

void chunk(std::vector<std::uint8_t>& out, const char* type, const std::vector<std::uint8_t>& data) {
  put32(out, static_cast<std::uint32_t>(data.size()));
  const std::size_t start = out.size();
  out.insert(out.end(), type, type + 4);
  out.insert(out.end(), data.begin(), data.end());
  put32(out, crc32(out.data() + start, out.size() - start));
}

// ---------------------------------------------------------------------------------------------------------------------------------------
// R's loess(y ~ x) (span 0.75, degree 2), at points between the first and the last x, as geom_smooth() draws it. Fitted directly at every
// point; R interpolates a fit at the vertices of a k-d tree, so its line differs a little.

void loess(const std::vector<double>& x, const std::vector<double>& y, std::vector<double>& at, std::vector<double>& fit) {
  const int n = static_cast<int>(x.size());
  const int q = std::max(3, static_cast<int>(std::floor(0.75 * n)));
  const double lo = *std::min_element(x.begin(), x.end()), hi = *std::max_element(x.begin(), x.end());
  std::vector<double> d(n);
  for (int k = 0; k < 80; k++) {
    const double x0 = lo + (hi - lo) * k / 79;
    for (int i = 0; i < n; i++) {
      d[i] = std::abs(x[i] - x0);
    }
    std::vector<double> sorted = d;
    std::nth_element(sorted.begin(), sorted.begin() + std::min(q, n) - 1, sorted.end());
    const double h = std::max(sorted[std::min(q, n) - 1], 1e-12) * (q > n ? static_cast<double>(q) / n : 1.0);
    // the weighted least squares fit of a + b u + c u^2, u = x - x0
    double m[3][4] = {};
    for (int i = 0; i < n; i++) {
      const double r = d[i] / h;
      if (r >= 1) {
        continue;
      }
      const double w = std::pow(1 - r * r * r, 3), u = x[i] - x0, v[3] = {1, u, u * u};
      for (int a = 0; a < 3; a++) {
        for (int b = 0; b < 3; b++) {
          m[a][b] += w * v[a] * v[b];
        }
        m[a][3] += w * v[a] * y[i];
      }
    }
    // Gaussian elimination with pivoting
    bool singular = false;
    for (int col = 0; col < 3 && !singular; col++) {
      int pivot = col;
      for (int r = col + 1; r < 3; r++) {
        if (std::abs(m[r][col]) > std::abs(m[pivot][col])) {
          pivot = r;
        }
      }
      if (std::abs(m[pivot][col]) < 1e-12 * (1 + std::abs(m[0][0]))) {
        singular = true;
        break;
      }
      std::swap(m[col], m[pivot]);
      for (int r = 0; r < 3; r++) {
        if (r != col) {
          const double f = m[r][col] / m[col][col];
          for (int c = col; c < 4; c++) {
            m[r][c] -= f * m[col][c];
          }
        }
      }
    }
    if (!singular) {
      at.push_back(x0);
      fit.push_back(m[0][3] / m[0][0]);
    }
  }
}

// the tree shapes plot: a line per tree, their mean, minimum and maximum
Figure shapes(const BartModel& model, bool depths, const std::string& title, const std::string& y_label) {
  const int draws = model.num_samples(), trees = model.num_trees();
  std::vector<int> d(static_cast<std::size_t>(draws) * trees), nodes(d.size());
  model.tree_shapes(d.data(), nodes.data());
  const std::vector<int>& v = depths ? d : nodes;
  Panel p;
  p.title = title;
  p.x_label = "MCMC Iteration";
  p.y_label = y_label;
  std::vector<double> iter(draws), lo(draws, INFINITY), hi(draws, -INFINITY);
  std::iota(iter.begin(), iter.end(), 1.0);
  // the mean over the trees of each draw, as R's (draws x trees, column-major: rows are draws)
  const std::vector<double> all(v.begin(), v.end());
  const std::vector<double> mean = reduce_matrix(all.data(), draws, trees, true, true, false);
  for (int k = 0; k < trees; k++) {
    std::vector<double> y(draws);
    for (int i = 0; i < draws; i++) {
      y[i] = v[static_cast<std::size_t>(k) * draws + i];
      lo[i] = std::min(lo[i], y[i]);
      hi[i] = std::max(hi[i], y[i]);
    }
    p.layers.push_back(line(iter, y, GRAY70, 0.5, 0.4));
  }
  p.layers.push_back(line(iter, mean, BLUE, 1));
  p.layers.push_back(line(iter, lo, BLACK));
  p.layers.push_back(line(iter, hi, BLACK));
  if (model.num_chains() > 1) {
    std::vector<double> at;
    for (int c = 1; c < model.num_chains(); c++) {
      at.push_back(static_cast<double>(c) * draws / model.num_chains());
    }
    p.layers.push_back(vlines(at, GRAY));
  }
  return {{p}};
}

void need_record(const BartModel& model) { require(model.num_iterations() > 0, "a loaded model has no record of the sampler"); }

}  // namespace

// ---------------------------------------------------------------------------------------------------------------------------------------

std::string Figure::to_json() const {
  Json j;
  j.raw("{\"panels\":[");
  for (std::size_t k = 0; k < panels.size(); k++) {
    const Panel& p = panels[k];
    if (k > 0) {
      j.raw(",");
    }
    j.raw("{\"title\":");
    j.text(p.title);
    j.raw(",\"subtitle\":");
    j.text(p.subtitle);
    j.raw(",\"x_label\":");
    j.text(p.x_label);
    j.raw(",\"y_label\":");
    j.text(p.y_label);
    j.raw(",\"theme\":");
    j.text(p.minimal ? "minimal" : "gray");
    j.raw(",\"x_limits\":");
    j.numbers({p.x_min, p.x_max});
    j.raw(",\"y_limits\":");
    j.numbers({p.y_min, p.y_max});
    j.raw(",\"categories\":[");
    for (std::size_t i = 0; i < p.categories.size(); i++) {
      if (i > 0) {
        j.raw(",");
      }
      j.text(p.categories[i]);
    }
    if (!p.y_categories.empty()) {
      j.raw("],\"y_categories\":[");
      for (std::size_t i = 0; i < p.y_categories.size(); i++) {
        j.raw(i > 0 ? "," : "");
        j.text(p.y_categories[i]);
      }
    }
    j.raw(p.y_absolute ? "],\"y_absolute\":true,\"layers\":[" : "],\"layers\":[");
    for (std::size_t i = 0; i < p.layers.size(); i++) {
      const Layer& l = p.layers[i];
      if (i > 0) {
        j.raw(",");
      }
      j.raw("{\"type\":");
      j.text(name_of(l.kind));
      j.raw(",\"x\":");
      j.numbers(l.x);
      j.raw(",\"y\":");
      j.numbers(l.y);
      j.raw(",\"x_end\":");
      j.numbers(l.x_end);
      j.raw(",\"y_end\":");
      j.numbers(l.y_end);
      j.raw(",\"intercept\":");
      j.number(l.intercept);
      j.raw(",\"slope\":");
      j.number(l.slope);
      j.raw(",\"color\":");
      j.color(l.color);
      j.raw(",\"colors\":[");
      for (std::size_t c = 0; c < l.colors.size(); c++) {
        if (c > 0) {
          j.raw(",");
        }
        j.color(l.colors[c]);
      }
      j.raw("],\"fill\":");
      j.color(l.fill);
      j.raw(",\"outline\":");
      j.raw(l.outline ? "true" : "false");
      j.raw(",\"shape\":");
      j.text(name_of(l.shape));
      j.raw(",\"shapes\":[");
      for (std::size_t c = 0; c < l.shapes.size(); c++) {
        if (c > 0) {
          j.raw(",");
        }
        j.text(name_of(l.shapes[c]));
      }
      j.raw("],\"size\":");
      j.number(l.size);
      j.raw(",\"alpha\":");
      j.number(l.alpha);
      j.raw(",\"dashed\":");
      j.raw(l.dashed ? "true" : "false");
      j.raw(",\"bar_width\":");
      j.number(l.bar_width);
      if (!l.labels.empty()) {
        j.raw(",\"labels\":[");
        for (std::size_t c = 0; c < l.labels.size(); c++) {
          j.raw(c > 0 ? "," : "");
          j.text(l.labels[c]);
        }
        j.raw("]");
      }
      j.raw("}");
    }
    j.raw("],\"legend\":");
    if (p.legend.labels.empty()) {
      j.raw("null");
    } else {
      j.raw("{\"title\":");
      j.text(p.legend.title);
      j.raw(",\"lines\":");
      j.raw(p.legend.lines ? "true" : "false");
      j.raw(",\"entries\":[");
      for (std::size_t i = 0; i < p.legend.labels.size(); i++) {
        if (i > 0) {
          j.raw(",");
        }
        j.raw("{\"label\":");
        j.text(p.legend.labels[i]);
        j.raw(",\"color\":");
        j.color(i < p.legend.colors.size() ? p.legend.colors[i] : BLACK);
        j.raw(",\"shape\":");
        j.text(name_of(i < p.legend.shapes.size() ? p.legend.shapes[i] : Shape::circle));
        j.raw(i < p.legend.dashed.size() && p.legend.dashed[i] ? ",\"dashed\":true}" : "}");
      }
      j.raw("]}");
    }
    j.raw("}");
  }
  j.raw("]}");
  return j.str();
}

std::vector<std::uint8_t> Figure::render(int width, int height, double scale) const {
  require(width >= 50 && height >= 50 && width <= 20000 && height <= 20000 && static_cast<long long>(width) * height <= 100000000LL,
          "an image must be 50 to 20000 pixels wide and high, and at most 100 million pixels");
  require(scale > 0 && scale <= 10, "scale must be above 0 and at most 10");
  require(!panels.empty(), "the figure has no panels");
  Canvas c(width, height);
  const double each = static_cast<double>(height) / panels.size();
  for (std::size_t k = 0; k < panels.size(); k++) {
    draw_panel(c, panels[k], {0, k * each, double(width), (k + 1) * each}, scale);
  }
  return c.rgba();
}

std::vector<std::uint8_t> Figure::png(int width, int height, double scale) const {
  const std::vector<std::uint8_t> pixels = render(width, height, scale);
  return png_of(pixels.data(), width, height);
}

std::vector<std::uint8_t> png_of(const std::uint8_t* rgba, int width, int height) {
  require(rgba != nullptr && width > 0 && height > 0, "there are no pixels");
  std::vector<std::uint8_t> out = {0x89, 'P', 'N', 'G', '\r', '\n', 0x1A, '\n'};
  std::vector<std::uint8_t> header;
  put32(header, static_cast<std::uint32_t>(width));
  put32(header, static_cast<std::uint32_t>(height));
  header.insert(header.end(), {8, 6, 0, 0, 0});  // 8 bits, RGBA, deflate, no filter, no interlace
  chunk(out, "IHDR", header);
  // the rows, each after its filter byte 0, in zlib's format with stored blocks of at most 65535 bytes
  const std::size_t row = static_cast<std::size_t>(width) * 4 + 1, total = row * height;
  std::vector<std::uint8_t> z = {0x78, 0x01};
  std::uint32_t a = 1, b = 0;
  std::vector<std::uint8_t> raw;
  raw.reserve(total);
  for (int y = 0; y < height; y++) {
    raw.push_back(0);
    raw.insert(raw.end(), rgba + static_cast<std::size_t>(y) * width * 4, rgba + static_cast<std::size_t>(y + 1) * width * 4);
  }
  for (std::uint8_t v : raw) {
    a = (a + v) % 65521;
    b = (b + a) % 65521;
  }
  for (std::size_t start = 0; start < total || total == 0; start += 65535) {
    const std::size_t len = std::min<std::size_t>(65535, total - start);
    z.push_back(start + len >= total ? 1 : 0);
    z.push_back(static_cast<std::uint8_t>(len & 255));
    z.push_back(static_cast<std::uint8_t>(len >> 8));
    z.push_back(static_cast<std::uint8_t>(~len & 255));
    z.push_back(static_cast<std::uint8_t>((~len >> 8) & 255));
    z.insert(z.end(), raw.begin() + static_cast<std::ptrdiff_t>(start), raw.begin() + static_cast<std::ptrdiff_t>(start + len));
    if (start + len >= total) {
      break;
    }
  }
  put32(z, (b << 16) | a);
  chunk(out, "IDAT", z);
  chunk(out, "IEND", {});
  return out;
}

// ---------------------------------------------------------------------------------------------------------------------------------------

namespace {
// c[0] + c[1] x + c[2] x^2 + ...
double polynomial(std::initializer_list<double> c, double x) {
  double sum = 0, power = 1;
  for (double coefficient : c) {
    sum += coefficient * power;
    power *= x;
  }
  return sum;
}

// The weights of the n sorted numbers in the numerator of W: Royston's (1992) approximation to the normalized best linear unbiased weights.
// They add up to 0, and their squares to 1.
std::vector<double> shapiro_wilk_weights(int n) {
  std::vector<double> a(n, 0.0);
  if (n == 3) {
    a[2] = std::sqrt(0.5);
    a[0] = -a[2];
    return a;
  }
  // Blom's approximation to the expected normal order statistics
  double sum_of_squares = 0;
  for (int i = 0; i < n; i++) {
    a[i] = normal_quantile_exact((i + 0.625) / (n + 0.25));
    sum_of_squares += a[i] * a[i];
  }
  // the outermost one or two on each side: the normalized statistic with a correction, a polynomial in 1 / sqrt(n)
  const double u = 1 / std::sqrt(static_cast<double>(n)), length = std::sqrt(sum_of_squares);
  std::vector<double> corrected = {a[n - 1] / length + polynomial({0, 0.221157, -0.147981, -2.071190, 4.434685, -2.706056}, u)};
  if (n > 5) {
    corrected.push_back(a[n - 2] / length + polynomial({0, 0.042981, -0.293762, -1.752461, 5.682633, -3.582633}, u));
  }
  // the others: the statistics, scaled to bring the sum of squares to 1
  const int num_corrected = static_cast<int>(corrected.size());
  double squares_to_fill = 1, squares_inside = 0;
  for (double weight : corrected) {
    squares_to_fill -= 2 * weight * weight;
  }
  for (int i = num_corrected; i < n - num_corrected; i++) {
    squares_inside += a[i] * a[i];
  }
  const double scale = std::sqrt(squares_to_fill / squares_inside);
  for (int i = num_corrected; i < n - num_corrected; i++) {
    a[i] *= scale;
  }
  for (int i = 0; i < num_corrected; i++) {
    a[n - 1 - i] = corrected[i];
    a[i] = -corrected[i];
  }
  return a;
}

// The p-value of W for n numbers, from 1 - W: exact for n = 3, else from a transformation of W that is close to normal (Royston 1992, 1995)
double shapiro_wilk_p_value(double one_minus_w, int n) {
  if (n == 3) {
    // (6 / pi) (asin(sqrt(W)) - asin(sqrt(3 / 4))), as asin(sqrt(W)) = pi / 2 - asin(sqrt(1 - W)) and asin(sqrt(3 / 4)) = pi / 3
    const double pi = 3.14159265358979323846;
    return std::max(0.0, 1 - 6 / pi * std::asin(std::sqrt(one_minus_w)));
  }
  const double log_rest = std::log(one_minus_w);  // -infinity for W = 1, whose p-value is 1
  double g, mean, sd;
  if (n <= 11) {
    const double bound = polynomial({-2.273, 0.459}, n);
    if (log_rest >= bound) {  // the end of the transformation's range; the smallest possible W stays inside it
      return 0;
    }
    g = -std::log(bound - log_rest);
    mean = polynomial({0.5440, -0.39978, 0.025054, -0.0006714}, n);
    sd = std::exp(polynomial({1.3822, -0.77857, 0.062767, -0.0020322}, n));
  } else {
    const double log_n = std::log(static_cast<double>(n));
    g = log_rest;
    mean = polynomial({-1.5861, -0.31082, -0.083751, 0.0038915}, log_n);
    sd = std::exp(polynomial({-0.4803, -0.082676, 0.0030302}, log_n));
  }
  return normal_cdf_unclamped((mean - g) / sd);  // the upper tail
}
}  // namespace

ShapiroWilk shapiro_wilk(std::vector<double> x) {
  x.erase(std::remove_if(x.begin(), x.end(), [](double v) { return !std::isfinite(v); }), x.end());
  require(x.size() >= 3 && x.size() <= 5000, "the Shapiro-Wilk test needs 3 to 5000 numbers");
  std::sort(x.begin(), x.end());
  const int n = static_cast<int>(x.size());
  const double smallest = x.front(), half_range = x.back() / 2 - smallest / 2;  // halves: the range itself may overflow
  require(half_range > 0.5e-19 * std::max(1.0, std::fabs(smallest)), "the numbers are all the same");
  // W does not depend on location and scale: the numbers moved to [0, 1], then to mean 0
  double mean = 0;
  for (double& v : x) {
    v = (v / 2 - smallest / 2) / half_range;
    mean += v / n;
  }
  const std::vector<double> a = shapiro_wilk_weights(n);
  double along = 0, total = 0;
  for (int i = 0; i < n; i++) {
    x[i] -= mean;
    along += a[i] * x[i];
    total += x[i] * x[i];
  }
  // a has length 1, so W = along^2 / total is the share of the numbers' squared length in the direction of a, and 1 - W that of what
  // remains when this part is taken away. As a sum of squares it keeps its digits when W is near 1, where 1 - W would lose them.
  double rest = 0;
  for (int i = 0; i < n; i++) {
    const double r = x[i] - along * a[i];
    rest += r * r;
  }
  const double one_minus_w = std::min(1.0, rest / total);
  ShapiroWilk result;
  result.w = 1 - one_minus_w;
  result.p_value = shapiro_wilk_p_value(one_minus_w, n);
  return result;
}

// ---------------------------------------------------------------------------------------------------------------------------------------

Figure residuals_qq(const std::vector<double>& residuals) {
  std::vector<double> e;
  for (double v : residuals) {
    if (std::isfinite(v)) {
      e.push_back(v);
    }
  }
  require(e.size() >= 3, "there must be at least 3 residuals");
  std::vector<double> tested = e;
  if (tested.size() > 5000) {
    std::vector<double> every;
    for (int i = 0; i < 5000; i++) {
      every.push_back(tested[static_cast<std::size_t>(static_cast<double>(i) * tested.size() / 5000)]);
    }
    tested = every;
  }
  const ShapiroWilk sw = shapiro_wilk(tested);
  const int n = static_cast<int>(e.size());
  std::vector<double> theoretical(n), sample = e;
  std::sort(sample.begin(), sample.end());
  const double a = n <= 10 ? 3.0 / 8 : 0.5;  // ppoints()
  for (int i = 0; i < n; i++) {
    theoretical[i] = normal_quantile_exact((i + 1 - a) / (n + 1 - 2 * a));
  }
  // the line through the quartiles, as qqline()
  const double q1 = quantile(e, 0.25), q3 = quantile(e, 0.75), z1 = normal_quantile_exact(0.25), z3 = normal_quantile_exact(0.75);
  const double slope = (q3 - q1) / (z3 - z1);
  Panel p;
  p.title = "Assessment of Normality\n p-val for shapiro-wilk test of normality of residuals: " + rounded(sw.p_value, 3);
  p.x_label = "Theoretical Quantiles";
  p.y_label = "Sample Quantiles";
  p.layers.push_back(points(theoretical, sample, BLUE));
  p.layers.push_back(abline(q1 - slope * z1, slope, true));
  return {{p}};
}

Figure residuals_vs(const std::vector<double>& x, const std::vector<double>& residuals, bool x_is_fitted) {
  require(x.size() == residuals.size() && !x.empty(), "there must be an x for every residual");
  Panel p;
  p.title = "Assessment of Heteroskedasticity\nFitted vs residuals";
  p.x_label = x_is_fitted ? "Fitted Values" : "Actual Values";
  p.y_label = "Residuals";
  p.layers.push_back(points(x, residuals, BLUE));
  p.layers.push_back(hlines({0}, BLACK));
  return {{p}};
}

Figure sigsq_trace(const BartModel& model) {
  need_record(model);
  require(!model.classification(), "There are no convergence diagnostics for classification.");
  const int rows = model.num_iterations() + 1, chains = model.num_chains(), burn_in = model.num_burn_in(), thin = model.thin();
  std::vector<double> record(static_cast<std::size_t>(rows) * chains);
  model.sigsq_record(record.data());
  // as R: the first chain's whole record, then the post burn-in iterations of every other chain
  const int per_chain = (model.num_samples() - 1) / chains + 1, L = thin * per_chain;
  std::vector<double> sigsqs(record.begin(), record.begin() + rows);
  for (int c = 1; c < chains; c++) {
    for (int t = burn_in; t < burn_in + L && t < rows; t++) {
      sigsqs.push_back(record[static_cast<std::size_t>(c) * rows + t]);
    }
  }
  const std::vector<double>& kept = model.sigsqs();
  const double avg = mean_of(kept);
  std::vector<double> iter(sigsqs.size());
  std::iota(iter.begin(), iter.end(), 1.0);
  Panel p;
  p.title = "Sigsq Estimates over MCMC Iteration";
  const Convergence conv = model.convergence();
  if (std::isnan(conv.rhat)) {
    p.subtitle = "split R-hat: not available (too few draws per chain)";
  } else {
    char t[64];
    std::snprintf(t, sizeof t, "%.3f", conv.rhat);
    p.subtitle = std::string("split R-hat = ") + t + (conv.rhat > 1.01 ? " (> 1.01!)" : "") + ", ESS bulk = " + rounded(conv.ess_bulk, 0) +
                 ", ESS tail = " + rounded(conv.ess_tail, 0) + " (" + std::to_string(chains) +
                 (chains == 1 ? " chain: its halves compared)" : " chains)");
  }
  p.x_label = "MCMC Iteration (green lines: after burn-in 95% CI)";
  p.y_label = "Sigsq by MCMC Iteration, avg after burn-in = " + rounded(avg, 3);
  p.layers.push_back(points(iter, sigsqs, GRAY70, 0.6, 0.5));
  p.layers.push_back(points(iter, sigsqs, RED, 0.6, 0.4));
  p.layers.push_back(hlines({quantile(kept, 0.025), quantile(kept, 0.975)}, DARKGREEN));
  p.layers.push_back(hlines({avg}, BLUE));
  std::vector<double> at = {static_cast<double>(burn_in)};
  for (int c = 1; c < chains; c++) {
    at.push_back(burn_in + 1.5 + static_cast<double>(c) * L);
  }
  p.layers.push_back(vlines(at, GRAY));
  p.y_min = quantile(sigsqs, 0.01);
  p.y_max = quantile(sigsqs, 0.99);
  return {{p}};
}

Figure acceptance(const BartModel& model) {
  need_record(model);
  const int rows = model.num_iterations() + 1, chains = model.num_chains(), burn_in = model.num_burn_in();
  std::vector<double> shares(static_cast<std::size_t>(rows) * chains);
  model.acceptance_record(shares.data());
  Panel p;
  p.title = "Percent Acceptance by MCMC Iteration";
  p.x_label = "MCMC Iteration";
  p.y_label = "% of Trees Accepting";
  std::vector<double> x, y;
  for (int t = 1; t <= burn_in; t++) {
    x.push_back(t);
    y.push_back(shares[t]);
  }
  p.layers.push_back(points(x, y, GREY));
  p.layers.push_back(line(x, y, BLACK, 0.8));
  p.legend.title = "Chain";
  p.legend.lines = true;
  for (int c = 0; c < chains; c++) {
    // as R: iterations burn_in + 1, ... with the records burn_in, ..., the last but one
    std::vector<double> ax, ay;
    for (int t = burn_in; t < rows - 1; t++) {
      ax.push_back(t + 1);
      ay.push_back(shares[static_cast<std::size_t>(c) * rows + t]);
    }
    p.layers.push_back(points(ax, ay, chain_color(c), 1.5, 0.7));
    p.layers.push_back(line(ax, ay, chain_color(c), 0.8, 0.7));
    if (ax.size() >= 4) {
      std::vector<double> sx, sy;
      loess(ax, ay, sx, sy);
      p.layers.push_back(line(sx, sy, chain_color(c), 1));
    }
    p.legend.labels.push_back(std::to_string(c + 1));
    p.legend.colors.push_back(chain_color(c));
    p.legend.shapes.push_back(Shape::circle);
  }
  p.layers.push_back(vlines({static_cast<double>(burn_in)}, GREY));
  p.y_min = 0;
  p.y_max = 1;
  return {{p}};
}

Figure tree_num_nodes(const BartModel& model) {
  return shapes(model, false, "Tree Num Nodes And Leaves by\nMCMC Iteration After Burn-in", "Tree Num Nodes and Leaves for all chains");
}

Figure tree_depths(const BartModel& model) {
  return shapes(model, true, "Tree Depth by MCMC Iteration After Burn-in", "Tree Depth for all chains");
}

namespace {
// ggplot2's default colors of n groups: hues evenly around the circle from 15 degrees, with chroma 100 and luminance 65, as R's hcl() makes them
std::uint32_t hue_color(int i, int n) {
  const double pi = 3.14159265358979323846, luminance = 65, chroma = 100;
  const double angle = (15 + 360.0 * i / n) * pi / 180;
  const double y = std::pow((luminance + 16) / 116, 3);
  const double u = chroma * std::cos(angle) / (13 * luminance) + 0.1978398, v = chroma * std::sin(angle) / (13 * luminance) + 0.4683363;
  const double x = 9 * y * u / (4 * v), z = -x / 3 - 5 * y + 3 * y / v;
  const auto channel = [](double linear) {
    const double s = linear > 0.00304 ? 1.055 * std::pow(linear, 1 / 2.4) - 0.055 : 12.92 * linear;
    return static_cast<std::uint32_t>(255 * std::min(1.0, std::max(0.0, s)) + 0.5);
  };
  return channel(3.240479 * x - 1.537150 * y - 0.498535 * z) << 16 | channel(-0.969256 * x + 1.875992 * y + 0.041556 * z) << 8 |
         channel(0.055648 * x - 0.204043 * y + 1.057311 * z);
}

// R's paste(strwrap(s, width), collapse = "\n"): lines of fewer than width letters
std::string wrapped_at(const std::string& s, std::size_t width) {
  std::istringstream words(s);
  std::string out, word;
  std::size_t length = 0;  // of the line
  while (words >> word) {
    if (length > 0 && length + 1 + word.size() >= width) {
      out += "\n";
      length = 0;
    } else if (length > 0) {
      out += " ";
      length++;
    }
    out += word;
    length += word.size();
  }
  return out;
}
}  // namespace

Figure build_draws(const Results& progress) {
  const auto has = [&](const char* name) { return std::any_of(progress.begin(), progress.end(), [&](const NamedArray& a) { return a.name == name; }); };
  require(has("draws_chain"), "There is nothing to plot: this kind of model does not show its draws while it is built.");
  const bool of_sigsq = has("draws_sigsq");
  const std::vector<double>&chain = find(progress, "draws_chain").values, &iteration = find(progress, "draws_iteration").values,
      &value = find(progress, of_sigsq ? "draws_sigsq" : "draws_num_leaves").values;
  if (chain.empty()) {
    return {};
  }
  const int most = 1000;  // points of a chain
  const long long last = static_cast<long long>(*std::max_element(iteration.begin(), iteration.end())), every = last / most + 1;
  std::vector<double> chains, all;
  std::vector<std::vector<double>> x, y;
  for (std::size_t i = 0; i < chain.size(); i++) {  // chain after chain
    if (static_cast<long long>(iteration[i]) % every != 0) {
      continue;
    }
    if (chains.empty() || chains.back() != chain[i]) {
      chains.push_back(chain[i]);
      x.emplace_back();
      y.emplace_back();
    }
    x.back().push_back(iteration[i]);
    y.back().push_back(value[i]);
    all.push_back(value[i]);
  }
  Panel p;
  p.title = of_sigsq ? "Sigsq by MCMC Iteration" : "Number of Leaves by MCMC Iteration";
  p.subtitle = wrapped_at(internal::convergence_line(progress), 90);
  p.x_label = "MCMC Iteration (gray line: the end of the burn-in)";
  p.y_label = of_sigsq ? "Sigsq" : "Number of leaves of all trees";
  p.legend.title = "Chain";
  p.legend.lines = true;
  const int num_chains = static_cast<int>(chains.size());
  for (int c = 0; c < num_chains; c++) {
    p.layers.push_back(line(std::move(x[c]), std::move(y[c]), hue_color(c, num_chains), 0.3, 0.7));
    p.legend.labels.push_back(std::to_string(static_cast<long long>(chains[c])));
    p.legend.colors.push_back(hue_color(c, num_chains));
    p.legend.shapes.push_back(Shape::none);
  }
  if (const double burn_in = find(progress, "draws_num_burn_in").values.at(0); static_cast<double>(last) >= burn_in) {
    p.layers.push_back(vlines({burn_in}, GRAY));
  }
  p.y_min = quantile(all, 0.01);  // the start is far off
  p.y_max = quantile(all, 0.99);
  return {{p}};
}

Figure y_vs_yhat(const std::vector<double>& y, const std::vector<double>& y_hat, const std::vector<double>& lower, const std::vector<double>& upper,
                 int intervals, double conf_level, bool in_sample) {
  require(y.size() == y_hat.size() && !y.empty(), "there must be a prediction for every response");
  require(intervals >= 0 && intervals <= 2, "intervals must be 0 (none), 1 (credible) or 2 (prediction)");
  require(intervals == 0 || (lower.size() == y.size() && upper.size() == y.size()), "there must be an interval for every response");
  Range r;
  r.add(y);
  r.add(y_hat);
  Panel p;
  p.x_label = "Actual Values";
  p.y_label = "Fitted Values";
  p.x_min = p.y_min = r.lo;
  p.x_max = p.y_max = r.hi;
  if (intervals == 0) {
    p.title = "Fitted vs. Actual Values";
    p.layers.push_back(points(y, y_hat, BLUE));
  } else {
    Layer seg;
    seg.kind = Layer::Kind::segments;
    seg.x = y;
    seg.x_end = y;
    seg.y = lower;
    seg.y_end = upper;
    seg.color = GRAY54;
    seg.size = 0.3;
    p.layers.push_back(seg);
    Layer pts = points(y, y_hat, DARKBLUE, 1.6);
    int inside = 0;
    for (std::size_t i = 0; i < y.size(); i++) {
      const bool in = y[i] >= lower[i] && y[i] <= upper[i];
      inside += in;
      pts.colors.push_back(in ? DARKBLUE : RED);
      pts.shapes.push_back(in ? Shape::circle : Shape::cross);
    }
    p.layers.push_back(pts);
    p.title = std::string(in_sample ? "In-Sample" : "Out-of-Sample") + " Fitted vs. Actual Values\nwith " + rounded(conf_level * 100, 0) + "% " +
              (intervals == 1 ? "Cred." : "Pred.") + " Int.'s (" + rounded(100.0 * inside / y.size(), 2) + "% coverage)";
    p.legend = {"In Interval", {"TRUE", "FALSE"}, {DARKBLUE, RED}, {Shape::circle, Shape::cross}, false};
  }
  p.layers.push_back(abline(0, 1, true));
  return {{p}};
}

Figure sigsq_histogram(const BartModel& model, double conf_level, bool sigma) {
  require(!model.classification(), "There are no sigsq's for classification.");
  require(conf_level > 0 && conf_level < 1, "conf_level must be between 0 and 1");
  std::vector<double> v = model.sigsqs();
  if (sigma) {
    for (double& x : v) {
      x = std::sqrt(x);
    }
  }
  const double a = quantile(v, 0.5 - conf_level / 2), b = quantile(v, 0.5 + conf_level / 2), avg = mean_of(v);
  Range r;
  r.add(v);
  // geom_histogram(bins = 100)
  const double width = r.hi > r.lo ? (r.hi - r.lo) / 99 : 0.1;
  Panel p;
  p.title = std::string("Histogram of ") + (sigma ? "Sigmas" : "Sigma^2s") + " After Burn-in";
  p.x_label = "Avg = " + rounded(avg, 2) + ", " + rounded(100 * conf_level, 10) + "% Credible Interval = [" + rounded(a, 2) + ", " + rounded(b, 2) + "]";
  p.y_label = "Count";
  p.layers.push_back(histogram(v, width, r.lo, GRAY70, WHITE, 0.5));
  p.layers.push_back(vlines({avg}, BLUE));
  p.layers.push_back(vlines({a, b}, RED));
  return {{p}};
}

Figure var_importance(const std::vector<std::string>& features, const std::vector<double>& mean, const std::vector<double>& sd, int num_replicates,
                      int num_plot) {
  require(mean.size() == features.size() && sd.size() == features.size() && !features.empty(), "there must be a mean and an sd for every feature");
  return bars_with_errors(features, mean, sd, num_replicates, num_plot, "Inclusion Proportion");
}

Figure interactions(const std::vector<std::string>& features, const Interactions& counts, int num_replicates, int num_plot) {
  const std::size_t p = features.size();
  require(p > 0 && counts.mean.size() == p * p && counts.sd.size() == p * p, "the matrices must have a row and a column for every feature");
  std::vector<std::string> names;
  std::vector<double> mean, sd;
  for (std::size_t i = 0; i < p; i++) {
    for (std::size_t j = i; j < p; j++) {
      names.push_back(features[i] + " x " + features[j]);
      mean.push_back(counts.mean[j * p + i]);
      sd.push_back(counts.sd[j * p + i]);
    }
  }
  return bars_with_errors(names, mean, sd, num_replicates, num_plot, "Relative Importance");
}

Figure partial_dependence(const std::vector<double>& values, const std::vector<double>& averages, int num_samples, double conf_level,
                          const std::string& feature, bool classification) {
  const std::size_t nv = values.size();
  require(nv >= 1 && num_samples >= 1 && averages.size() == nv * num_samples, "averages must be values.size() x num_samples");
  require(conf_level > 0 && conf_level < 1, "conf_level must be between 0 and 1");
  std::vector<double> avg(nv), lo(nv), hi(nv);
  for (std::size_t v = 0; v < nv; v++) {
    std::vector<double> row(num_samples);
    for (int s = 0; s < num_samples; s++) {
      row[s] = averages[v + nv * s];
    }
    avg[v] = mean_of(row);
    lo[v] = quantile(row, (1 - conf_level) / 2);
    hi[v] = quantile(row, 1 - (1 - conf_level) / 2);
  }
  Range r;
  r.add(lo);
  r.add(hi);
  Panel p;
  p.title = "Partial Dependence Plot";
  p.y_label = classification ? "Partial Effect (Probits)" : "Partial Effect";
  p.x_label = feature + " plotted at specified quantiles";
  Layer ribbon;
  ribbon.kind = Layer::Kind::ribbon;
  ribbon.x = values;
  ribbon.y = lo;
  ribbon.y_end = hi;
  ribbon.fill = GRAY87;
  p.layers.push_back(ribbon);
  p.layers.push_back(line(values, lo, BLUE));
  p.layers.push_back(line(values, hi, BLUE));
  p.layers.push_back(line(values, avg, BLACK, 1));
  p.layers.push_back(points(values, avg, BLACK));
  p.y_min = r.lo;
  p.y_max = r.hi;
  return {{p}};
}

Figure multiclass_partial_dependence(const std::vector<double>& values, const std::vector<double>& averages, int num_samples,
                                     const std::vector<std::string>& class_labels, double conf_level, const std::string& feature) {
  const std::size_t nv = values.size(), K = class_labels.size();
  require(nv >= 1 && num_samples >= 1 && K >= 1 && averages.size() == nv * num_samples * K, "averages must be values.size() x num_samples x classes");
  const std::size_t of_class = nv * static_cast<std::size_t>(num_samples);
  Figure out;
  Range r;
  for (std::size_t k = 0; k < K; k++) {
    Panel p = partial_dependence(values, std::vector<double>(averages.begin() + k * of_class, averages.begin() + (k + 1) * of_class), num_samples, conf_level,
                                 feature, false).panels[0];
    // R's look: black, without the lines at the ends of the band
    p.layers = {p.layers[0], line(values, p.layers[3].y, BLACK), p.layers[4]};
    p.minimal = true;
    p.title = class_labels[k];
    p.y_label = "Partial Effect (class probability)";
    if (k + 1 < K) {
      p.x_label.clear();
    }
    r.add(p.layers[0].y);
    r.add(p.layers[0].y_end);
    out.panels.push_back(std::move(p));
  }
  for (Panel& p : out.panels) {  // the panels share their axes, as facet_wrap()'s
    p.y_min = r.lo;
    p.y_max = r.hi;
  }
  return out;
}

Figure multiclass_var_importance(const std::vector<std::string>& features, const std::vector<double>& mean, int num_plot) {
  require(mean.size() == features.size() && !features.empty(), "there must be a mean for every feature");
  return bars_with_errors(features, mean, std::vector<double>(mean.size(), NaN), 1, num_plot, "Inclusion Proportion (average over the forests)");
}

Figure multiclass_permutation_test(const PermutationTest& test, const std::string& title) {
  const std::vector<double>& null = test.permuted_fits;
  require(!null.empty(), "there are no permutations");
  Range r;
  r.add(null);
  require(r.ok(), "the permuted fits are not numbers");
  const int num_bins = std::min(50, std::max(10, static_cast<int>(std::nearbyint(null.size() / 4.0))));
  double width = (r.hi - r.lo) / (num_bins - 1);  // geom_histogram(bins = ): bins centered at multiples of the width
  if (!(width > 0)) {
    width = std::max(std::abs(r.lo), 1.0) / 1000;
  }
  Panel p;
  p.minimal = true;
  p.title = title + "\nNull Samples of Multiclass Brier Scores";
  p.x_label = "permutation samples\n pval = " + rounded(test.p_value, 3);
  p.y_label = "count";
  p.layers.push_back(histogram(null, width, 0, GRAY70, WHITE, 0.2));
  p.layers.push_back(vlines({test.fit}, BLUE, 1));
  p.x_min = std::min(r.lo, test.fit) - width;
  p.x_max = std::max(r.hi, test.fit) + width;
  return {{p}};
}

Figure rmse_by_num_trees(const std::vector<int>& tree_counts, const std::vector<double>& rmses, int num_replicates, bool in_sample) {
  const std::size_t k = tree_counts.size();
  require(k >= 1 && num_replicates >= 1 && rmses.size() == k * num_replicates, "rmses must be num_replicates x tree_counts.size()");
  std::vector<double> x, mean, lower, upper;
  for (std::size_t j = 0; j < k; j++) {
    std::vector<double> col;
    for (int r = 0; r < num_replicates; r++) {
      col.push_back(rmses[j * num_replicates + r]);
    }
    const double m = mean_of(col), sd = num_replicates > 1 ? sd_of(col.data(), num_replicates) : 0;
    if (!std::isfinite(m)) {
      continue;
    }
    x.push_back(tree_counts[j]);
    mean.push_back(m);
    lower.push_back(m - 1.96 * sd / std::sqrt(static_cast<double>(num_replicates)));
    upper.push_back(m + 1.96 * sd / std::sqrt(static_cast<double>(num_replicates)));
  }
  Range r;
  r.add(mean);
  r.add(lower);
  r.add(upper);
  const std::string where = in_sample ? "In-Sample" : "Out-Of-Sample";
  Panel p;
  p.title = where + " RMSE by Number of Trees";
  p.x_label = "Number of Trees";
  p.y_label = where + " RMSE";
  p.layers.push_back(line(x, mean, BLACK));
  p.layers.push_back(points(x, mean, BLACK));
  if (num_replicates > 1) {
    p.layers.push_back(errorbars(x, lower, upper, GREY, 0.2, 0.3));
  }
  if (r.ok()) {
    p.y_min = r.lo;
    p.y_max = r.hi;
  }
  return {{p}};
}

static Figure null_samples(const PermutationTest& test, bool classification, int num_rows, const std::string& title, const std::string& of) {
  const std::vector<double>& null = test.permuted_fits;
  require(!null.empty(), "there are no permutations");
  Range r;
  r.add(null);
  require(r.ok(), "the permuted fits are not numbers");
  const int num_bins = std::min(50, std::max(10, static_cast<int>(std::nearbyint(null.size() / 4.0))));
  double width = (r.hi - r.lo) / num_bins;
  if (classification) {
    require(num_rows > 0, "num_rows is needed for classification");
    width = std::max(1.0, std::ceil(width * num_rows - 1e-8)) / num_rows;
  } else if (width == 0) {
    width = std::max(std::abs(r.lo), 1.0) / 1000;
  }
  Panel p;
  p.minimal = true;
  p.title = title + "\n" + "Null Samples of " + of;
  p.x_label = "permutation samples\n pval = " + rounded(test.p_value, 3);
  p.y_label = "count";
  p.layers.push_back(histogram(null, width, r.lo, GRAY70, WHITE, 0.2));
  p.layers.push_back(vlines({test.fit}, BLUE, 1));
  p.x_min = std::min(r.lo, test.fit) - width;
  p.x_max = std::max(r.hi, test.fit) + width;
  return {{p}};
}

Figure permutation_test(const PermutationTest& test, bool classification, int num_rows, const std::string& title) {
  return null_samples(test, classification, num_rows, title, classification ? "Misclassification Errors" : "Pseudo-R^2's");
}

Figure ordinal_permutation_test(const PermutationTest& test, const std::string& title) {
  return null_samples(test, false, 0, title, "Ranked Probability Scores");
}

// ---- The checks of models

namespace {

constexpr std::uint32_t GRAY50 = 0x7F7F7F, GRAY60 = 0x999999, GRAY80 = 0xCCCCCC;

Layer ribbon(std::vector<double> x, std::vector<double> lower, std::vector<double> upper, std::uint32_t fill, double alpha) {
  Layer l;
  l.kind = Layer::Kind::ribbon;
  l.x = std::move(x);
  l.y = std::move(lower);
  l.y_end = std::move(upper);
  l.fill = fill;
  l.alpha = alpha;
  return l;
}

Layer segments(std::vector<double> x, std::vector<double> y, std::vector<double> x_end, std::vector<double> y_end, std::uint32_t color) {
  Layer l;
  l.kind = Layer::Kind::segments;
  l.x = std::move(x);
  l.y = std::move(y);
  l.x_end = std::move(x_end);
  l.y_end = std::move(y_end);
  l.color = color;
  return l;
}

Layer bars_at(std::vector<double> x, std::vector<double> y, double width, std::uint32_t fill, double outline_width) {
  Layer l;
  l.kind = Layer::Kind::bars;
  l.x = std::move(x);
  l.y = std::move(y);
  l.bar_width = width;
  l.fill = fill;
  l.color = WHITE;
  l.outline = true;
  l.size = outline_width;
  return l;
}

// geom_step(): from each point to the right, then up or down to the next
Layer steps(const std::vector<double>& x, const std::vector<double>& y, std::uint32_t color) {
  std::vector<double> a, b;
  for (std::size_t i = 0; i < x.size(); i++) {
    if (i > 0) {
      a.push_back(x[i]);
      b.push_back(y[i - 1]);
    }
    a.push_back(x[i]);
    b.push_back(y[i]);
  }
  return line(std::move(a), std::move(b), color);
}

std::string percent(double conf_level) { return internal::r_format({100 * conf_level}, 7)[0]; }

// format(round(p, 3), trim = TRUE)
std::vector<std::string> short_p_values(const std::vector<double>& p) {
  std::vector<double> r;
  for (const double v : p) {
    r.push_back(std::isnan(v) ? v : internal::round_share(v));
  }
  std::vector<std::string> out = internal::r_format(r, 7);
  for (std::string& s : out) {
    s.erase(0, s.find_first_not_of(' '));
  }
  return out;
}

void same_sizes(std::initializer_list<std::size_t> sizes) {
  for (const std::size_t s : sizes) {
    require(s == *sizes.begin() && s > 0, "the columns of the table must have the same length, and at least one row");
  }
}

// The panels of a facet_wrap(): the title above the first, the label of the x axis below the last, the names as subtitles
void as_facets(Figure& f, const std::string& title, const std::string& x_label) {
  f.panels.front().title = title;
  f.panels.back().x_label = x_label;
}

}  // namespace

Figure probability_calibration(const std::vector<std::string>& point_level, const std::vector<double>& predicted, const std::vector<double>& observed,
                               const std::vector<double>& lower, const std::vector<double>& upper, const std::vector<std::string>& levels, double conf_level) {
  same_sizes({point_level.size(), predicted.size(), observed.size(), lower.size(), upper.size()});
  require(!levels.empty(), "there are no levels");
  Figure out;
  for (const std::string& level : levels) {
    std::vector<double> x, y, lo, hi;
    for (std::size_t i = 0; i < predicted.size(); i++) {
      if (point_level[i] == level) {
        x.push_back(predicted[i]);
        y.push_back(observed[i]);
        lo.push_back(lower[i]);
        hi.push_back(upper[i]);
      }
    }
    Panel p;
    p.x_min = p.y_min = 0;
    p.x_max = p.y_max = 1;
    p.y_label = "Observed Share";
    p.subtitle = levels.size() > 1 ? level : "";
    p.layers = {abline(0, 1, true), line(x, y, GRAY60), segments(x, lo, x, hi, BLUE), points(x, y, BLUE)};
    out.panels.push_back(std::move(p));
  }
  as_facets(out, "Assessment of Calibration\nHeld-out probabilities, with " + percent(conf_level) + "% intervals",
            levels.size() == 1 ? "Predicted Probability of \"" + levels[0] + "\"" : "Predicted Probability");
  return out;
}

Figure predictive_calibration(const std::vector<double>& density, double density_lower, double density_upper, const std::vector<double>& level,
                              const std::vector<double>& coverage, const std::vector<double>& lower, const std::vector<double>& upper, const std::vector<double>& from,
                              const std::vector<double>& to, const std::vector<double>& group_coverage, const std::vector<double>& group_lower,
                              const std::vector<double>& group_upper, double coverage_level, double conf_level) {
  require(!density.empty(), "the histogram has no bars");
  same_sizes({level.size(), coverage.size(), lower.size(), upper.size()});
  same_sizes({from.size(), to.size(), group_coverage.size(), group_lower.size(), group_upper.size()});
  const double B = static_cast<double>(density.size());
  std::vector<double> middle;
  for (std::size_t b = 0; b < density.size(); b++) {
    middle.push_back((static_cast<double>(b) + 0.5) / B);
  }
  Panel left, right, groups;
  left.title = "Assessment of the Predictive Distribution\nHeld-out responses, with " + percent(conf_level) + "% bands";
  left.x_label = "PIT";
  left.y_label = "Density of the PIT";
  left.layers = {bars_at(middle, density, 1 / B, GRAY70, 0.5), ribbon({0, 1}, {density_lower, density_lower}, {density_upper, density_upper}, BLUE, 0.15), abline(1, 0, true)};
  right.x_label = "Level of the Interval";
  right.y_label = "Share of the responses in the\ncentral interval of each level";
  right.layers = {ribbon(level, lower, upper, BLUE, 0.15), line(level, coverage, BLUE), abline(0, 1, true)};
  std::vector<double> center;
  for (std::size_t g = 0; g < from.size(); g++) {
    center.push_back((from[g] + to[g]) / 2);
  }
  groups.x_label = "Prediction";
  groups.y_label = "Share of the responses in the\n" + percent(coverage_level) + "% prediction interval";
  groups.layers = {segments(center, group_lower, center, group_upper, BLUE), segments(from, group_coverage, to, group_coverage, BLUE), points(center, group_coverage, BLUE),
                   abline(coverage_level, 0, true)};
  // the dashed line is in view wherever the shares are
  groups.y_min = coverage_level;
  groups.y_max = coverage_level;
  for (std::size_t g = 0; g < from.size(); g++) {
    groups.y_min = std::min(groups.y_min, group_lower[g]);
    groups.y_max = std::max(groups.y_max, group_upper[g]);
  }
  Figure out;
  out.panels = {std::move(left), std::move(right), std::move(groups)};
  return out;
}

Figure posterior_predictive(const std::vector<std::string>& statistic, const std::vector<double>& observed, const std::vector<double>& p_value,
                            const std::vector<double>& replicated) {
  same_sizes({statistic.size(), observed.size(), p_value.size()});
  const std::size_t S = statistic.size(), R = replicated.size() / S;
  require(R >= 1 && replicated.size() == S * R, "replicated must be sets x statistics");
  const std::vector<std::string> p = short_p_values(p_value);
  Figure out;
  for (std::size_t s = 0; s < S; s++) {
    const double* v = replicated.data() + s * R;
    const double lo = *std::min_element(v, v + R), hi = *std::max_element(v, v + R);
    // R's own bars, so that a statistic whose simulated values are all equal has one too
    const double width = hi > lo ? (hi - lo) / 30 : std::max(std::abs(v[0]), 1.0) / 50;
    double count[30] = {};
    for (std::size_t g = 0; g < R; g++) {
      count[static_cast<int>(std::min(std::floor((v[g] - lo) / width), 29.0))]++;
    }
    std::vector<double> x, y;
    for (int b = 0; b < 30; b++) {
      if (count[b] > 0) {
        x.push_back(lo + (b + 0.5) * width);
        y.push_back(count[b]);
      }
    }
    Panel panel;
    panel.subtitle = statistic[s] + " (p = " + p[s] + ")";
    panel.y_label = "Number of Draws";
    panel.layers = {bars_at(x, y, width, GRAY70, 0.2), vlines({observed[s]}, BLUE, 1)};
    out.panels.push_back(std::move(panel));
  }
  as_facets(out, "Posterior Predictive Checks\nSimulated values, with the observed one in blue", "Value of the Statistic");
  return out;
}

Figure brier_scores(const std::vector<double>& time, const std::vector<double>& brier, const std::vector<double>& brier_km) {
  same_sizes({time.size(), brier.size(), brier_km.size()});
  Panel p;
  p.title = "Assessment of Survival Predictions\nBrier score with censoring weights (smaller is better)";
  p.x_label = "Time";
  p.y_label = "Brier Score";
  p.y_min = 0;
  Layer km = line(time, brier_km, BLACK);
  km.dashed = true;
  p.layers = {line(time, brier, BLUE), km, points(time, brier, BLUE, 0.8), points(time, brier_km, BLACK, 0.8)};
  p.legend.labels = {"model", "Kaplan-Meier"};
  p.legend.colors = {BLUE, BLACK};
  p.legend.lines = true;
  p.legend.dashed = {false, true};
  Figure out;
  out.panels = {std::move(p)};
  return out;
}

Figure risk_groups(const std::vector<std::string>& group, const std::vector<double>& time, const std::vector<double>& predicted, const std::vector<double>& observed,
                   const std::vector<double>& lower, const std::vector<double>& upper, double conf_level) {
  same_sizes({group.size(), time.size(), predicted.size(), observed.size(), lower.size(), upper.size()});
  Range times;
  times.add(time);
  Figure out;
  for (std::size_t first = 0; first < group.size();) {
    std::size_t last = first;
    std::vector<double> t, s, km, at, lo, hi;
    for (; last < group.size() && group[last] == group[first]; last++) {
      t.push_back(time[last]);
      s.push_back(predicted[last]);
      km.push_back(observed[last]);
      if (!std::isnan(lower[last])) {
        at.push_back(time[last]);
        lo.push_back(lower[last]);
        hi.push_back(upper[last]);
      }
    }
    Panel p;
    p.subtitle = group[first];
    p.y_label = "Survival Probability";
    p.x_min = times.lo;
    p.x_max = times.hi;
    p.y_min = 0;
    p.y_max = 1;
    if (!at.empty()) {
      p.layers.push_back(ribbon(at, lo, hi, GRAY80, 1));
    }
    p.layers.push_back(steps(t, km, BLACK));
    p.layers.push_back(steps(t, s, BLUE));
    out.panels.push_back(std::move(p));
    first = last;
  }
  as_facets(out, "Assessment of Survival by Risk Group\nPredicted (blue), Kaplan-Meier with " + percent(conf_level) + "% intervals", "Time");
  return out;
}

Figure propensity_overlap(const std::vector<double>& propensity, const std::vector<double>& treatment, const std::string& source) {
  same_sizes({propensity.size(), treatment.size()});
  std::vector<double> middle, treated(30, 0.0), control(30, 0.0);
  for (int b = 0; b < 30; b++) {
    middle.push_back((b + 0.5) / 30);
  }
  for (std::size_t i = 0; i < propensity.size(); i++) {
    const double b = std::min(std::floor(propensity[i] * 30), 29.0);
    if (b >= 0) {
      (treatment[i] == 1 ? treated : control)[static_cast<std::size_t>(b)] += treatment[i] == 1 ? 1 : -1;
    }
  }
  Panel p;
  p.title = "Assessment of Overlap\nPropensity scores " + source;
  p.x_label = "Propensity Score";
  p.y_label = "Number of Units";
  p.x_min = 0;
  p.x_max = 1;
  p.y_absolute = true;
  p.layers = {bars_at(middle, treated, 1.0 / 30, BLUE, 0.2), bars_at(middle, control, 1.0 / 30, GRAY60, 0.2), hlines({0}, BLACK)};
  p.legend.labels = {"treated", "control"};
  p.legend.colors = {BLUE, GRAY60};
  Figure out;
  out.panels = {std::move(p)};
  return out;
}

Figure covariate_balance(const std::vector<std::string>& covariate, const std::vector<double>& difference, const std::vector<double>& weighted_difference,
                         const std::string& estimand) {
  same_sizes({covariate.size(), difference.size(), weighted_difference.size()});
  std::vector<std::size_t> order;
  for (std::size_t j = 0; j < covariate.size(); j++) {
    if (!std::isnan(difference[j])) {
      order.push_back(j);
    }
  }
  require(!order.empty(), "no covariate has a standardized difference");
  std::stable_sort(order.begin(), order.end(), [&](std::size_t a, std::size_t b) { return std::abs(difference[a]) < std::abs(difference[b]); });
  Panel p;
  std::vector<double> before, after, y;
  for (const std::size_t j : order) {
    p.y_categories.push_back(covariate[j]);
    y.push_back(static_cast<double>(y.size() + 1));
    before.push_back(std::abs(difference[j]));
    after.push_back(std::abs(weighted_difference[j]));
  }
  p.title = "Assessment of Balance\nCovariates before and after weighting for the " + estimand;
  p.x_label = "Absolute Standardized Mean Difference";
  p.x_min = 0;
  Layer rule = vlines({0.1}, BLACK);
  rule.dashed = true;
  p.layers = {rule, points(before, y, GRAY50, 2, 1, Shape::open_circle), points(after, y, BLUE, 2)};
  p.legend.labels = {"unweighted", "weighted"};
  p.legend.colors = {GRAY50, BLUE};
  p.legend.shapes = {Shape::open_circle, Shape::circle};
  Figure out;
  out.panels = {std::move(p)};
  return out;
}

Figure confounding_sensitivity(const std::string& estimand, double bias_estimate, double bias_interval, double strength_estimate, double sd_y,
                               const std::vector<std::string>& covariate, const std::vector<double>& difference, const std::vector<double>& effect, const std::vector<double>& bias) {
  same_sizes({covariate.size(), difference.size(), effect.size(), bias.size()});
  Layer known = points({}, {}, BLACK), names;
  names.kind = Layer::Kind::texts;
  names.color = BLACK;
  double most = std::max(1.5 * strength_estimate, 0.1);
  for (std::size_t j = 0; j < covariate.size(); j++) {
    if (!std::isnan(bias[j])) {
      known.x.push_back(std::abs(difference[j]));
      known.y.push_back(std::abs(effect[j]));
      names.labels.push_back(covariate[j]);
      most = std::max({most, known.x.back(), known.y.back()});
    }
  }
  most *= 1.15;
  names.x = known.x;
  names.y = known.y;
  Panel p;
  p.title = "Sensitivity of the " + estimand + " to an Unmeasured Confounder\nObserved covariates as points, by their absolute values";
  p.x_label = "Difference between the Arms (in sd of the confounder)";
  p.y_label = "Effect on the Response\n(in sd, per sd of the confounder)";
  p.x_min = p.y_min = 0;
  p.x_max = p.y_max = most;
  p.legend.lines = true;
  for (const bool of_interval : {false, true}) {
    const double needed = std::abs(of_interval ? bias_interval : bias_estimate) / sd_y;
    if (!(needed > 0)) {
      continue;  // it is 0 already
    }
    Layer curve = line({}, {}, BLUE);
    curve.dashed = of_interval;
    for (int i = 0; i < 200; i++) {
      const double x = most / 200 + (most - most / 200) * i / 199, y = needed / x;
      if (y <= 3 * most) {  // the rest is far above the panel
        curve.x.push_back(x);
        curve.y.push_back(y);
      }
    }
    p.layers.push_back(std::move(curve));
    p.legend.labels.push_back(of_interval ? "interval reaches 0" : "estimate becomes 0");
    p.legend.colors.push_back(BLUE);
    p.legend.shapes.push_back(Shape::none);
    p.legend.dashed.push_back(of_interval);
  }
  p.layers.push_back(std::move(known));
  p.layers.push_back(std::move(names));
  Figure out;
  out.panels = {std::move(p)};
  return out;
}

Figure error_regions(const std::vector<std::string>& region, const std::vector<double>& n, const std::vector<double>& mean_error, const std::vector<double>& lower,
                     const std::vector<double>& upper, const std::vector<double>& p_value, double conf_level) {
  same_sizes({region.size(), n.size(), mean_error.size(), lower.size(), upper.size(), p_value.size()});
  const std::vector<std::string> p_text = short_p_values(p_value);
  Panel p;
  std::vector<double> y;
  for (std::size_t r = region.size(); r-- > 0;) {  // the first region on top
    p.y_categories.push_back(region[r] + "\n(n = " + std::to_string(static_cast<long long>(n[r])) + ", p = " + p_text[r] + ")");
    y.push_back(static_cast<double>(r + 1));
  }
  p.title = "Assessment of Systematic Error by Region\nMean held-out errors and " + percent(conf_level) + "% intervals";
  p.x_label = "Mean Error (response minus prediction)";
  p.layers = {vlines({0}, BLACK), segments(lower, y, upper, y, BLUE), points(mean_error, y, BLUE)};
  Figure out;
  out.panels = {std::move(p)};
  return out;
}

Figure extrapolation(const std::vector<double>& dissimilarity, const std::vector<double>& flagged, const std::vector<double>& training, double threshold) {
  same_sizes({dissimilarity.size(), flagged.size()});
  Panel p;
  p.title = "Assessment of Extrapolation\n" + std::to_string(std::count(flagged.begin(), flagged.end(), 1.0)) + " of " + std::to_string(flagged.size()) +
            " new rows are beyond the threshold";
  p.x_label = "Dissimilarity to the Nearest Training Row";
  p.y_label = "Share of the Rows up to It";
  p.legend.lines = true;
  for (const bool fresh : {false, true}) {
    std::vector<double> x, share;
    for (const double v : fresh ? dissimilarity : training) {
      if (!std::isnan(v)) {
        x.push_back(v);
      }
    }
    if (x.empty()) {
      continue;
    }
    std::sort(x.begin(), x.end());
    for (std::size_t i = 0; i < x.size(); i++) {
      share.push_back(static_cast<double>(i + 1) / static_cast<double>(x.size()));
    }
    const std::uint32_t color = fresh ? BLUE : GRAY50;
    p.layers.push_back(steps(x, share, color));
    p.layers.push_back(points(x, share, color, 0.8));
    p.legend.labels.insert(p.legend.labels.begin(), fresh ? "new" : "training");  // in the order of the alphabet, as R's
    p.legend.colors.insert(p.legend.colors.begin(), color);
  }
  Layer rule = vlines({threshold}, BLACK);
  rule.dashed = true;
  p.layers.push_back(std::move(rule));
  Figure out;
  out.panels = {std::move(p)};
  return out;
}

Figure variable_selection(const SelectedVariables& s, int num_plot) {
  const std::size_t p = s.features.size();
  require(p > 0 && s.inclusion.size() == p && s.local_cutoff.size() == p && s.global_se_cutoff.size() == p,
          "the selection must have an inclusion and the cutoffs of every feature");
  std::vector<int> order(p);
  std::iota(order.begin(), order.end(), 0);
  std::stable_sort(order.begin(), order.end(), [&](int a, int b) { return s.inclusion[a] > s.inclusion[b]; });
  std::vector<int> shown;
  for (int j : order) {
    if (s.inclusion[j] > 0 && (num_plot <= 0 || static_cast<int>(shown.size()) < num_plot)) {
      shown.push_back(j);
    }
  }
  require(!shown.empty(), "every inclusion proportion is 0");
  const auto in = [](const std::vector<int>& v, int j) { return std::find(v.begin(), v.end(), j) != v.end(); };
  Panel local, global;
  local.title = "Local Procedure";
  global.title = "Simul. Max and SE Procedures";
  double top = std::isfinite(s.global_max_cutoff) ? s.global_max_cutoff * 1.1 : 0;
  Layer local_seg, global_seg, local_pts, global_pts;
  local_seg.kind = global_seg.kind = Layer::Kind::segments;
  local_seg.color = FORESTGREEN;
  global_seg.color = BLUE;
  local_pts.kind = global_pts.kind = Layer::Kind::points;
  local_pts.size = global_pts.size = 1.5;
  for (std::size_t i = 0; i < shown.size(); i++) {
    const int j = shown[i];
    const double x = static_cast<double>(i) + 1;
    for (Panel* panel : {&local, &global}) {
      panel->categories.push_back(s.features[j]);
    }
    local_seg.x.push_back(x);
    local_seg.x_end.push_back(x);
    local_seg.y.push_back(0);
    local_seg.y_end.push_back(s.local_cutoff[j]);
    global_seg.x.push_back(x);
    global_seg.x_end.push_back(x);
    global_seg.y.push_back(0);
    global_seg.y_end.push_back(s.global_se_cutoff[j]);
    local_pts.x.push_back(x);
    local_pts.y.push_back(s.inclusion[j]);
    local_pts.shapes.push_back(in(s.chosen[0], j) ? Shape::circle : Shape::open_circle);
    global_pts.x.push_back(x);
    global_pts.y.push_back(s.inclusion[j]);
    global_pts.shapes.push_back(in(s.chosen[1], j) ? Shape::circle : in(s.chosen[2], j) ? Shape::star : Shape::open_circle);
    for (double v : {s.inclusion[j], s.local_cutoff[j], s.global_se_cutoff[j]}) {
      if (std::isfinite(v)) {
        top = std::max(top, v);
      }
    }
  }
  for (Panel* panel : {&local, &global}) {
    panel->minimal = true;
    panel->y_label = "proportion included";
    panel->y_min = 0;
    panel->y_max = top;
  }
  local.layers = {local_seg, local_pts};
  global.layers = {global_seg};
  if (std::isfinite(s.global_max_cutoff)) {
    global.layers.push_back(hlines({s.global_max_cutoff}, RED));
  }
  global.layers.push_back(global_pts);
  return {{local, global}};
}

// ---- The trees of a posterior sample (bartMachine(print_tree_illustrations = TRUE)) ----------------------------------------------------

namespace {

// zlib's format with deflate's fixed codes and matches found at the last place of the same three bytes and a row above: small code, and enough for
// pictures that are mostly white. Bytes come in parts, each compressed by itself.
class Deflater {
 public:
  explicit Deflater(std::size_t row) : row_(row), out_{0x78, 0x01} {}  // row: bytes per row

  void add(const std::vector<std::uint8_t>& in) {
    for (std::uint8_t v : in) {
      a_ = (a_ + v) % 65521;
      b_ = (b_ + a_) % 65521;
    }
    bits(0, 1);  // not the last block
    bits(1, 2);  // fixed codes
    std::vector<std::ptrdiff_t> last(1 << 15, -1);
    const auto slot = [&](std::size_t i) { return ((in[i] | (in[i + 1] << 8) | (std::uint32_t(in[i + 2]) << 16)) * 2654435761u) >> 17; };
    const std::size_t n = in.size();
    for (std::size_t i = 0; i < n;) {
      std::size_t length = 0, distance = 0;
      if (i + 3 <= n) {
        const std::size_t most = std::min<std::size_t>(258, n - i);
        const auto try_distance = [&](std::size_t d) {
          std::size_t l = 0;
          while (l < most && in[i + l] == in[i + l - d]) {
            l++;
          }
          if (l > length) {
            length = l;
            distance = d;
          }
        };
        std::ptrdiff_t& place = last[slot(i)];
        if (place >= 0 && i - static_cast<std::size_t>(place) <= 32768) {
          try_distance(i - static_cast<std::size_t>(place));
        }
        if (length < most && row_ <= 32768 && i >= row_) {
          try_distance(row_);
        }
        place = static_cast<std::ptrdiff_t>(i);
      }
      if (length < 3) {
        literal(in[i++]);
        continue;
      }
      match(static_cast<int>(length), static_cast<int>(distance));
      i += length;
      if (i + 2 <= n) {
        last[slot(i - 1)] = static_cast<std::ptrdiff_t>(i - 1);  // so that a run goes on at once
      }
    }
    literal(256);  // the end of the block
  }

  std::vector<std::uint8_t> finish() {
    bits(1, 1);  // the last block, an empty one
    bits(1, 2);
    literal(256);
    if (num_held_ > 0) {
      bits(0, 8 - num_held_);
    }
    put32(out_, (b_ << 16) | a_);
    return std::move(out_);
  }

 private:
  void bits(std::uint32_t value, int count) {  // the lowest first
    held_ |= value << num_held_;
    for (num_held_ += count; num_held_ >= 8; num_held_ -= 8) {
      out_.push_back(static_cast<std::uint8_t>(held_ & 255));
      held_ >>= 8;
    }
  }
  void code(std::uint32_t value, int count) {  // a Huffman code: the highest bit first
    for (int k = count - 1; k >= 0; k--) {
      bits((value >> k) & 1, 1);
    }
  }
  void literal(int v) {
    if (v < 144) {
      code(static_cast<std::uint32_t>(0x30 + v), 8);
    } else if (v < 256) {
      code(static_cast<std::uint32_t>(0x190 + v - 144), 9);
    } else if (v < 280) {
      code(static_cast<std::uint32_t>(v - 256), 7);
    } else {
      code(static_cast<std::uint32_t>(0xC0 + v - 280), 8);
    }
  }
  void match(int length, int distance) {
    if (length == 258) {
      literal(285);
    } else {  // eight lengths without extra bits, then four codes for each number of extra bits
      const int l = length - 3;
      int extra = 0;
      while (l >> (extra + 3) != 0) {
        extra++;
      }
      literal(257 + (extra == 0 ? l : 4 * extra + (l >> extra)));
      bits(static_cast<std::uint32_t>(l & ((1 << extra) - 1)), extra);
    }
    const int d = distance - 1;  // likewise, four without and two codes for each number
    int extra = 0;
    while (d >> (extra + 2) != 0) {
      extra++;
    }
    code(static_cast<std::uint32_t>(extra == 0 ? d : 2 * extra + (d >> extra)), 5);
    bits(static_cast<std::uint32_t>(d & ((1 << extra) - 1)), extra);
  }

  std::size_t row_;
  std::vector<std::uint8_t> out_;
  std::uint32_t held_ = 0, a_ = 1, b_ = 0;
  int num_held_ = 0;
};

constexpr int TREE_UNIT = 90, WIDEST = 30000;  // R's: pixels per leaf and per level, and at most in a picture

void require_sample(const BartModel& model, int sample) { require(sample >= 0 && sample < model.num_samples(), "there is no such sample"); }

}  // namespace

TreeLayout tree_layout(const BartModel& model, int sample) {
  require_sample(model, sample);
  const NodeTable nodes = model.node_table(nullptr, sample);
  const std::vector<std::string>& features = model.features();
  const double lowest = model.y_min(), range = model.y_max() - model.y_min();
  TreeLayout out;
  const std::size_t n = nodes.tree.size();
  out.x.assign(n, 0);
  long long total_width = 0;
  for (std::size_t start = 0; start < n;) {
    std::size_t end = start;
    int num_leaves = 0;
    for (; end < n && nodes.tree[end] == nodes.tree[start]; end++) {
      const bool leaf = nodes.is_leaf[end] != 0;
      num_leaves += leaf ? 1 : 0;
      out.tree.push_back(static_cast<int>(nodes.tree[end]));
      out.node.push_back(static_cast<int>(nodes.node[end]));
      out.depth.push_back(static_cast<int>(nodes.depth[end]));
      out.left.push_back(leaf ? -1 : static_cast<int>(nodes.left[end]));
      if (leaf) {
        const double value = nodes.leaf_value[end];
        out.label.push_back(internal::r_signif(model.classification() ? value : (value + 0.5) * range + lowest, 3));
      } else {
        out.label.push_back(features[static_cast<std::size_t>(nodes.split_feature[end])] + " <= " + internal::r_signif(nodes.split_value[end], 3));
      }
      out.deepest = std::max(out.deepest, out.depth.back());
    }
    // the leaves from left to right: a walk that goes left first, with the nodes still to visit on a stack
    std::vector<std::size_t> waiting = {start};
    double next = 0;
    while (!waiting.empty()) {
      const std::size_t i = waiting.back();
      waiting.pop_back();
      if (out.left[i] < 0) {
        out.x[i] = ++next;
      } else {
        const std::size_t left = start + static_cast<std::size_t>(out.left[i]);
        waiting.push_back(left + 1);
        waiting.push_back(left);
      }
    }
    for (std::size_t i = end; i-- > start;) {  // daughters come after their node
      if (out.left[i] >= 0) {
        const std::size_t left = start + static_cast<std::size_t>(out.left[i]);
        out.x[i] = (out.x[left] + out.x[left + 1]) / 2;
      }
    }
    total_width += num_leaves + 1;
    out.num_trees++;
    start = end;
  }
  out.width = static_cast<int>(std::min<long long>(WIDEST, TREE_UNIT * total_width));
  out.height = TREE_UNIT * (out.deepest + 2);
  return out;
}

std::string TreeLayout::to_json() const {
  Json j;
  j.raw("{\"width\":" + std::to_string(width) + ",\"height\":" + std::to_string(height) + ",\"trees\":[");
  for (std::size_t start = 0, end; start < tree.size(); start = end) {
    for (end = start; end < tree.size() && tree[end] == tree[start]; end++) {
    }
    j.raw(start == 0 ? "{\"x\":" : ",{\"x\":");
    const auto part = [&](const auto& v) { return std::vector<double>(v.begin() + static_cast<std::ptrdiff_t>(start), v.begin() + static_cast<std::ptrdiff_t>(end)); };
    j.numbers(part(x));
    j.raw(",\"depth\":");
    j.numbers(part(depth));
    j.raw(",\"left\":");
    j.numbers(part(left));
    j.raw(",\"label\":[");
    for (std::size_t i = start; i < end; i++) {
      if (i > start) {
        j.raw(",");
      }
      j.text(label[i]);
    }
    j.raw("]}");
  }
  j.raw("]}");
  return j.str();
}

std::vector<std::uint8_t> tree_illustration(const BartModel& model, int sample) {
  const TreeLayout t = tree_layout(model, sample);
  const std::size_t n = t.tree.size();
  // the width of a leaf: 90 pixels, or less if all trees would not fit in the widest picture
  std::vector<double> origin(static_cast<std::size_t>(t.num_trees) + 1, 0);  // of the trees, in leaves
  for (std::size_t i = 0; i < n; i++) {
    double& end = origin[static_cast<std::size_t>(t.tree[i]) + 1];
    end = std::max(end, t.x[i] + 1);
  }
  std::partial_sum(origin.begin(), origin.end(), origin.begin());
  const double unit = t.width / origin.back(), line_width = 0.75;  // R's lwd 1 (1/96 inch) at 72 pixels per inch
  const font::Size& f = Canvas::size_of(9);
  constexpr std::uint32_t FRAME = 0xCCCCCC, TITLE = 0x666666;  // gray80, gray40

  std::vector<std::uint8_t> out = {0x89, 'P', 'N', 'G', '\r', '\n', 0x1A, '\n'};
  std::vector<std::uint8_t> header;
  put32(header, static_cast<std::uint32_t>(t.width));
  put32(header, static_cast<std::uint32_t>(t.height));
  header.insert(header.end(), {8, 3, 0, 0, 0});  // 8 bits, palette, deflate, no filter, no interlace
  chunk(out, "IHDR", header);
  // white, grays, black and blue have as much red as green: 16 steps of these by 16 of blue are a palette with every color of the drawing, and enough for
  // smooth edges
  std::vector<std::uint8_t> palette;
  for (int color = 0; color < 256; color++) {
    const auto level = [](int step) { return static_cast<std::uint8_t>(17 * step); };
    palette.insert(palette.end(), {level(color / 16), level(color / 16), level(color % 16)});
  }
  chunk(out, "PLTE", palette);
  Deflater deflater(static_cast<std::size_t>(t.width) + 1);
  // level by level, as the widest pictures would need a gigabyte at once
  for (int top = 0; top < t.height; top += TREE_UNIT) {
    check_for_interrupt();
    Canvas c(t.width, TREE_UNIT);
    const auto reaches = [&](double y0, double y1) { return y1 >= top - 20 && y0 <= top + TREE_UNIT + 20; };
    const auto centered = [&](double x, double y, const std::string& s, std::uint32_t color) {
      if (reaches(y, y)) {
        c.text(std::round(x - Canvas::width_of(s, f) / 2), std::round(y - top - (f.ascent + f.descent) / 2.0), s, f, color);
      }
    };
    for (int m = 0; m < t.num_trees; m++) {
      const std::size_t k = static_cast<std::size_t>(m);
      const double x0 = origin[k] * unit, x1 = origin[k + 1] * unit;
      for (double x : {x0, x1}) {
        c.segment(x, -1, x, TREE_UNIT + 1, line_width, FRAME);
      }
      for (double y : {0.0, static_cast<double>(t.height)}) {
        if (reaches(y, y)) {
          c.segment(x0, y - top, x1, y - top, line_width, FRAME);
        }
      }
      centered((x0 + x1) / 2, 0.3 * TREE_UNIT, "sample " + std::to_string(sample + 1) + ", tree " + std::to_string(m + 1), TITLE);
    }
    const auto X = [&](std::size_t i) { return (origin[static_cast<std::size_t>(t.tree[i])] + t.x[i]) * unit; };
    const auto Y = [&](std::size_t i) { return static_cast<double>(TREE_UNIT) * (t.depth[i] + 1); };
    for (std::size_t i = 0; i < n; i++) {
      if (t.left[i] < 0 || !reaches(Y(i), Y(i) + TREE_UNIT)) {
        continue;
      }
      const std::size_t left = i - static_cast<std::size_t>(t.node[i]) + static_cast<std::size_t>(t.left[i]);
      for (std::size_t d : {left, left + 1}) {
        c.segment(X(i), Y(i) - top, X(d), Y(i) - top, line_width, BLACK);
        c.segment(X(d), Y(i) - top, X(d), Y(d) - top, line_width, BLACK);
      }
    }
    for (std::size_t i = 0; i < n; i++) {  // a rule above its line, the value of a leaf below its end
      centered(X(i), Y(i) + (t.left[i] >= 0 ? -7 : 7), t.label[i], t.left[i] >= 0 ? BLACK : BLUE);
    }
    const std::vector<std::uint8_t> pixels = c.rgba();
    std::vector<std::uint8_t> rows;
    rows.reserve((static_cast<std::size_t>(t.width) + 1) * TREE_UNIT);
    for (std::size_t i = 0; i < pixels.size(); i += 4) {
      if (i % (static_cast<std::size_t>(t.width) * 4) == 0) {
        rows.push_back(0);  // the filter of the row: none
      }
      rows.push_back(static_cast<std::uint8_t>((pixels[i] + 8) / 17 * 16 + (pixels[i + 2] + 8) / 17));
    }
    deflater.add(rows);
  }
  chunk(out, "IDAT", deflater.finish());
  chunk(out, "IEND", {});
  return out;
}

std::string tree_illustration_name(int sample) {
  char name[64];
  std::snprintf(name, sizeof name, "BART_sample_%05d.png", sample + 1);
  return name;
}

void print_tree_illustrations(const BartModel& model, const std::string& directory, const ShareDone& progress) {
  const int num_samples = model.num_samples();
  for (int g = 0; g < num_samples; g++) {
    check_for_interrupt();
    const std::vector<std::uint8_t> bytes = tree_illustration(model, g);
    const std::string path = (directory.empty() ? "." : directory) + "/" + tree_illustration_name(g);
    std::unique_ptr<std::FILE, int (*)(std::FILE*)> file(std::fopen(path.c_str(), "wb"), std::fclose);
    if (!file || std::fwrite(bytes.data(), 1, bytes.size(), file.get()) != bytes.size() || std::fclose(file.release()) != 0) {
      throw std::runtime_error("cannot write the file " + path);
    }
    if (progress && !progress(static_cast<double>(g + 1) / num_samples)) {
      throw Interrupted();
    }
  }
}

std::string tree_illustrations_message(const BartModel& model) {
  return "printing the illustrations of the trees of " + std::to_string(model.num_samples()) + " posterior samples, which is slow...\n";
}

}  // namespace plot
}  // namespace bart
