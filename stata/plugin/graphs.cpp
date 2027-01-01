// From the description of a figure (bindings/plot/README.md) to the graph commands of Stata that draw it
#include "engine.hpp"

#include <algorithm>
#include <cstdlib>
#include <map>

namespace {

using Numbers = std::vector<double>;

// "#RRGGBB" -> "R G B", with %opacity if it is not opaque (Stata 15 and later know opacity)
std::string rgb(const std::string& color, double alpha = 1, bool opacity = true) {
  if (color.size() != 7 || color[0] != '#' || color.find_first_not_of("0123456789abcdefABCDEF", 1) != std::string::npos) {
    throw Fail(198, "not a color: " + color);
  }
  std::string out = "\"";
  for (int i = 1; i < 7; i += 2) {
    out += (i > 1 ? " " : "") + std::to_string(std::strtol(color.substr(static_cast<std::size_t>(i), 2).c_str(), nullptr, 16));
  }
  if (opacity && alpha < 1) {
    out += "%" + std::to_string(static_cast<int>(std::lround(100 * std::max(alpha, 0.0))));
  }
  return out + "\"";
}

// Texts go into commands between double quotes: a double quote would end the text, and ` and $ would be taken for macros
std::string clean(const std::string& text) {
  std::string out;
  for (const char c : text) {
    if (c != '$') {
      out += c == '"' || c == '`' ? '\'' : c;
    }
  }
  return out;
}

std::string in_one_line(const std::string& text) {
  std::string out = clean(text);
  std::replace(out.begin(), out.end(), '\n', ' ');
  return out;
}

// A text of several lines as Stata takes it: "line 1" "line 2"
std::string quoted(const std::string& text) {
  std::string out = "\"";
  for (const char c : clean(text)) {
    out += c == '\n' ? std::string("\" \"") : std::string(1, c);
  }
  return out + "\"";
}

// The same as one label of an axis: `""line 1" "line 2""'
std::string axis_label(const std::string& text) {
  const std::string lines = quoted(text);
  return text.find('\n') == std::string::npos ? lines : "`\"" + lines + "\"'";
}

const char* line_width(double mm) { return mm <= 0.3 ? "thin" : mm <= 0.6 ? "medium" : mm <= 1.0 ? "medthick" : "thick"; }
const char* mark_size(double mm) { return mm <= 1.0 ? "vsmall" : mm <= 1.6 ? "small" : mm <= 2.5 ? "medsmall" : "medium"; }

const std::map<std::string, std::string> SYMBOLS = {{"circle", "O"}, {"open_circle", "Oh"}, {"cross", "X"}, {"star", "+"}};

std::string numbers_in_line(const Numbers& values) {
  std::string out;
  for (const double v : values) {
    if (std::isfinite(v)) {
      out += (out.empty() ? "" : " ") + number_in_graph(v);
    }
  }
  return out;
}

struct Range {
  double low = INFINITY, high = -INFINITY;
  void add(double v) {
    if (std::isfinite(v)) {
      low = std::min(low, v);
      high = std::max(high, v);
    }
  }
  void add(const Numbers& values, double around = 0) {
    for (const double v : values) {
      add(v - around);
      add(v + around);
    }
  }
};

// The limits of an axis, with the 5% that ggplot2 leaves on either side. Stata's range() only widens an axis; it never cuts data off.
std::string scale_of(double low, double high) {
  const bool has_low = std::isfinite(low), has_high = std::isfinite(high);
  if (has_low && has_high) {
    const double pad = 0.05 * (high - low);
    return number_in_graph(low - pad) + " " + number_in_graph(high + pad);
  }
  return has_low ? number_in_graph(low) : has_high ? number_in_graph(high) : "";
}

// About five round numbers from low to high, each labelled without its sign: -20 "20" -10 "10" 0 "0" 10 "10"
std::string without_sign(double low, double high) {
  const double rough = (high > low ? high - low : 1) / 5, ten = std::pow(10, std::floor(std::log10(rough)));
  const double step = ten * (rough / ten < 1.5 ? 1 : rough / ten < 3.5 ? 2 : rough / ten < 7.5 ? 5 : 10);
  std::string out;
  for (double k = std::ceil(low / step - 1e-9); k <= std::floor(high / step + 1e-9); k++) {
    const std::string size = format("%.10g", std::fabs(k * step));
    out += (out.empty() ? "" : " ") + std::string(k < 0 ? "-" : "") + size + " \"" + size + "\"";
  }
  return out;
}

class Panel {
 public:
  Panel(const Json& panel, std::string prefix, std::string graph, bool nodraw, bool opacity, bool of_check, Drawing& out)
      : panel_(panel), prefix_(std::move(prefix)), graph_(std::move(graph)), nodraw_(nodraw), opacity_(opacity), of_check_(of_check), out_(out) {}

  std::string command() {
    ranges();
    const std::vector<Json>& layers = panel_["layers"].items();
    for (std::size_t i = 0; i < layers.size();) {
      i += add_layer(layers, i);
    }
    add_legend();
    if (plots_.empty()) {  // only lines across the panel: twoway needs a plot
      const std::string empty = column("none", {});
      plots_.push_back("(scatter " + empty + " " + empty + ")");
    }
    add_texts();
    return "twoway " + join(plots_) + ", " + join(options_);
  }

 private:
  std::string column(const std::string& suffix, Numbers values) {
    const std::string name = prefix_ + "_" + suffix;
    for (double& v : values) {
      v = std::isfinite(v) ? v : NONE;
    }
    out_.names.push_back(name);
    out_.columns.push_back(std::move(values));
    return name;
  }

  // the range of the data, for lines across the panel and segments to its edge
  void ranges() {
    Range xs, ys, across;  // across: the lines, which do not widen Stata's axis
    for (const Json& layer : panel_["layers"].items()) {
      const std::string& type = layer["type"].text();
      const Numbers x = layer["x"].numbers(), y = layer["y"].numbers();
      if (type == "hlines") {
        ys.add(y);
      } else if (type == "vlines") {
        across.add(x);
      } else if (type != "abline") {
        xs.add(x, type == "bars" ? layer["bar_width"].number() / 2 : 0);
        ys.add(y);
        if (type == "segments") {
          xs.add(layer["x_end"].numbers());
        }
        if (type == "ribbon" || type == "errorbars" || type == "segments") {
          ys.add(layer["y_end"].numbers());
        }
        if (type == "bars") {
          ys.add(0.0);
        }
      }
    }
    categories_ = panel_["categories"].texts();
    x_low_ = panel_["x_limits"].items().at(0).number();
    x_high_ = panel_["x_limits"].items().at(1).number();
    y_low_ = panel_["y_limits"].items().at(0).number();
    y_high_ = panel_["y_limits"].items().at(1).number();
    y_categories_ = panel_["y_categories"].texts();
    if (!y_categories_.empty()) {
      y_low_ = 0.4;
      y_high_ = static_cast<double>(y_categories_.size()) + 0.6;
    }
    y_from_ = std::isfinite(y_low_) ? y_low_ : ys.low;
    if (!categories_.empty()) {
      x_low_ = 0.4;
      x_high_ = static_cast<double>(categories_.size()) + 0.6;
    }
    if (across.low < xs.low || across.high > xs.high) {
      x_across_ = scale_of(std::min(across.low, xs.low), std::max(across.high, xs.high));
    }
    xs.add(across.low);
    xs.add(across.high);
    x_from_ = std::isfinite(x_low_) ? x_low_ : std::isfinite(xs.low) ? xs.low : 0;
    x_to_ = std::isfinite(x_high_) ? x_high_ : std::isfinite(xs.high) ? xs.high : 1;
    if (x_to_ <= x_from_) {
      x_to_ = x_from_ + 1;
    }
    y_top_ = std::isfinite(y_high_) ? y_high_ : std::isfinite(ys.high) ? ys.high : 1;
  }

  static std::string look(const Json& layer) {
    return layer["type"].text() + "|" + layer["color"].text() + "|" + shortest(layer["alpha"].number()) + "|" + (layer["dashed"].truth() ? "dash" : "solid") + "|" +
           line_width(layer["size"].number());
  }

  // The parts of a line within the limits of the y axis and ggplot2's 5% around them, if there are both: R cuts it there, and Stata would widen the axis to all of it
  void cut(Numbers& x, Numbers& y) const {
    if (!std::isfinite(y_low_) || !std::isfinite(y_high_)) {
      return;
    }
    const double pad = 0.05 * (y_high_ - y_low_), low = y_low_ - pad, high = y_high_ + pad;
    Numbers cut_x, cut_y;
    const auto add = [&](double a, double b) {
      cut_x.push_back(a);
      cut_y.push_back(b);
    };
    for (std::size_t i = 0; i < y.size(); i++) {
      if (i > 0 && std::isfinite(y[i - 1]) && std::isfinite(y[i])) {
        const double from = y[i - 1], to = y[i];
        const bool up = to > from;
        for (const double bound : {up ? low : high, up ? high : low}) {
          if ((from < bound && bound < to) || (to < bound && bound < from)) {
            add(x[i - 1] + (bound - from) / (to - from) * (x[i] - x[i - 1]), bound);
            if (up == (bound == high)) {  // the line leaves
              add(NONE, NONE);
            }
          }
        }
      }
      if (!std::isfinite(y[i])) {
        add(NONE, NONE);
      } else if (y[i] >= low && y[i] <= high) {
        add(x[i], y[i]);
      }
    }
    if (cut_x.empty()) {
      add(NONE, NONE);
    }
    x = std::move(cut_x);
    y = std::move(cut_y);
  }

  // Adds the layer (or several lines of the same look); returns how many it took
  std::size_t add_layer(const std::vector<Json>& layers, std::size_t at) {
    const Json& layer = layers[at];
    const std::string& type = layer["type"].text();
    const std::string tag = "l" + std::to_string(at + 1), &color = layer["color"].text();
    const std::string width = line_width(layer["size"].number());
    const std::string line = std::string(" lpattern(") + (layer["dashed"].truth() ? "dash" : "solid") + ") lwidth(" + width + ")";
    const double alpha = layer["alpha"].number();
    Numbers x = layer["x"].numbers(), y = layer["y"].numbers(), x_end = layer["x_end"].numbers(), y_end = layer["y_end"].numbers();
    if (type == "points") {
      points(layer, tag, x, y);
    } else if (type == "line") {
      // Lines of the same look that follow one another (one per tree in the convergence plots) are one plot, with a missing value between them, at
      // which cmissing(n) breaks the line: a twoway command of hundreds of plots would be slow, and may be too long
      std::size_t taken = 1;
      cut(x, y);
      for (; at + taken < layers.size() && look(layers[at + taken]) == look(layer); taken++) {
        Numbers more_x = layers[at + taken]["x"].numbers(), more_y = layers[at + taken]["y"].numbers();
        cut(more_x, more_y);
        x.push_back(NONE);
        y.push_back(NONE);
        x.insert(x.end(), more_x.begin(), more_x.end());
        y.insert(y.end(), more_y.begin(), more_y.end());
      }
      const std::string x_name = column(tag + "_x", x), y_name = column(tag + "_y", y);
      plots_.push_back("(line " + y_name + " " + x_name + ", lcolor(" + rgb(color, alpha, opacity_) + ")" + line + " cmissing(n))");
      return taken;
    } else if (type == "hlines" || type == "vlines") {
      const std::string values = numbers_in_line(type == "hlines" ? y : x);
      if (!values.empty()) {
        options_.push_back(std::string(type == "hlines" ? "yline(" : "xline(") + values + ", lcolor(" + rgb(color) + ")" + line + ")");
        const bool after_bars = std::any_of(layers.begin(), layers.begin() + static_cast<std::ptrdiff_t>(at), [](const Json& before) { return before["type"].text() == "bars"; });
        if (of_check_ && type == "vlines" && after_bars) {  // Stata draws xline() behind the bars, and its value does not count for the labels of the axis
          const std::string at_x = column(tag + "_x", x), from = column(tag + "_y", Numbers(x.size(), 0.0)), to = column(tag + "_y2", Numbers(x.size(), y_top_));
          plots_.push_back("(pcspike " + from + " " + at_x + " " + to + " " + at_x + ", lcolor(" + rgb(color) + ")" + line + ")");
        }
      }
    } else if (type == "abline") {
      plots_.push_back("(function y = (" + number_in_graph(layer["intercept"].number()) + ") + (" + number_in_graph(layer["slope"].number()) + ")*x, range(" +
                       number_in_graph(x_from_) + " " + number_in_graph(x_to_) + ") lcolor(" + rgb(color) + ")" + line + ")");
    } else if (type == "segments") {
      for (double& v : y_end) {  // an end that is not finite goes to the edge of the panel: here to its largest y
        v = std::isfinite(v) ? v : y_top_;
      }
      const std::string y1 = column(tag + "_y", y), x1 = column(tag + "_x", x), y2 = column(tag + "_y2", y_end), x2 = column(tag + "_x2", x_end);
      plots_.push_back("(pcspike " + y1 + " " + x1 + " " + y2 + " " + x2 + ", lcolor(" + rgb(color) + ") lwidth(" + width + "))");
    } else if (type == "bars") {
      const std::string x_name = column(tag + "_x", x), y_name = column(tag + "_y", y), fill = rgb(layer["fill"].text());
      plots_.push_back("(bar " + y_name + " " + x_name + ", barwidth(" + number_in_graph(layer["bar_width"].number()) + ") fcolor(" + fill + ") lcolor(" +
                       (layer["outline"].truth() ? rgb(color) : fill) + ") lwidth(" + width + "))");
    } else if (type == "errorbars" || type == "ribbon") {
      const std::string y1 = column(tag + "_y", y), y2 = column(tag + "_y2", y_end), x_name = column(tag + "_x", x);
      plots_.push_back((type == "ribbon" ? "(rarea " : "(rcap ") + y1 + " " + y2 + " " + x_name +
                       (type == "ribbon" ? ", fcolor(" + rgb(layer["fill"].text(), alpha, opacity_) + ") lwidth(none))" : ", lcolor(" + rgb(color) + ") lwidth(" + width + "))"));
    } else if (type == "texts") {  // centered above the points
      const std::vector<std::string> labels = layer["labels"].texts();
      for (std::size_t i = 0; i < x.size() && i < labels.size(); i++) {
        if (std::isfinite(x[i]) && std::isfinite(y[i])) {
          options_.push_back("text(" + number_in_graph(y[i]) + " " + number_in_graph(x[i]) + " " + quoted(labels[i]) + ", placement(north) size(vsmall) margin(vsmall) color(" + rgb(color) + "))");
        }
      }
    } else {
      throw Fail(198, "this version does not know the layer " + type + ": update bartmachine for Stata");
    }
    return 1;
  }

  void points(const Json& layer, const std::string& tag, const Numbers& x, const Numbers& y) {
    const std::vector<std::string> colors = layer["colors"].texts(), shapes = layer["shapes"].texts();
    std::vector<std::pair<std::string, std::string>> looks;  // color and shape, in the order in which they come
    std::vector<std::pair<Numbers, Numbers>> members;
    for (std::size_t i = 0; i < x.size(); i++) {
      if (!std::isfinite(x[i]) || !std::isfinite(y[i])) {
        continue;
      }
      const std::pair<std::string, std::string> look(colors.empty() ? layer["color"].text() : colors.at(i), shapes.empty() ? layer["shape"].text() : shapes.at(i));
      std::size_t g = 0;
      while (g < looks.size() && looks[g] != look) {
        g++;
      }
      if (g == looks.size()) {
        looks.push_back(look);
        members.emplace_back();
      }
      members[g].first.push_back(x[i]);
      members[g].second.push_back(y[i]);
    }
    for (std::size_t g = 0; g < looks.size(); g++) {
      const auto symbol = SYMBOLS.find(looks[g].second);
      if (symbol == SYMBOLS.end()) {
        throw Fail(198, "this version does not know the shape " + looks[g].second + ": update bartmachine for Stata");
      }
      const std::string suffix = looks.size() > 1 ? tag + "g" + std::to_string(g + 1) : tag;
      const std::string x_name = column(suffix + "_x", members[g].first), y_name = column(suffix + "_y", members[g].second);
      plots_.push_back("(scatter " + y_name + " " + x_name + ", msymbol(" + symbol->second + ") mcolor(" + rgb(looks[g].first, layer["alpha"].number(), opacity_) +
                       ") msize(" + mark_size(layer["size"].number()) + "))");
    }
  }

  void add_legend() {
    const Json& legend = panel_["legend"];
    const std::vector<Json>& entries = legend["entries"].items();
    if (entries.empty()) {
      options_.push_back("legend(off)");
      return;
    }
    // Each key is a plot of its own without points (a variable of missing values), so that the keys are those of the figure whatever the layers are
    const std::string empty = column("na", {});
    std::vector<std::string> order;
    for (const Json& entry : entries) {
      const auto found = SYMBOLS.find(entry["shape"].text());
      const std::string symbol = found == SYMBOLS.end() ? "O" : found->second, color = rgb(entry["color"].text());
      const bool lines = legend["lines"].truth();
      const std::string line = " lcolor(" + color + ")" + (entry["dashed"].truth() ? " lpattern(dash)" : "") + ")";
      if (entry["shape"].text() == "none") {
        plots_.push_back("(line " + empty + " " + empty + "," + line);
      } else {
        plots_.push_back((lines ? "(connected " : "(scatter ") + empty + " " + empty + ", msymbol(" + symbol + ") mcolor(" + color + ")" + (lines ? line : ")"));
      }
      order.push_back(std::to_string(plots_.size()) + " \"" + in_one_line(entry["label"].text()) + "\"");
    }
    const std::string& title = legend["title"].text();
    options_.push_back("legend(order(" + join(order) + ")" + (title.empty() ? "" : " title(" + quoted(title) + ", size(small))") + " position(3) cols(1))");
  }

  void add_texts() {
    if (!panel_["title"].text().empty()) {
      options_.push_back("title(" + quoted(panel_["title"].text()) + ", position(11) size(medsmall))");
    }
    if (!panel_["subtitle"].text().empty()) {
      options_.push_back("subtitle(" + quoted(panel_["subtitle"].text()) + ", position(11) size(small))");
    }
    options_.push_back("xtitle(" + quoted(panel_["x_label"].text()) + ")");
    options_.push_back("ytitle(" + quoted(panel_["y_label"].text()) + ")");
    if (!categories_.empty()) {
      std::string labels;
      for (std::size_t i = 0; i < categories_.size(); i++) {
        labels += (i > 0 ? " " : "") + std::to_string(i + 1) + " \"" + in_one_line(categories_[i]) + "\"";
      }
      options_.push_back("xlabel(" + labels + ", angle(90))");
      options_.push_back("xscale(range(0.4 " + number_in_graph(x_high_) + "))");
    } else if (const std::string scale = scale_of(x_low_, x_high_); !scale.empty()) {
      options_.push_back("xscale(range(" + scale + "))");
    } else if (!x_across_.empty()) {
      options_.push_back("xscale(range(" + x_across_ + "))");
    }
    if (!y_categories_.empty()) {
      std::string labels;
      for (std::size_t i = 0; i < y_categories_.size(); i++) {
        labels += (i > 0 ? " " : "") + std::to_string(i + 1) + " " + axis_label(y_categories_[i]);
      }
      options_.push_back("ylabel(" + labels + ", angle(horizontal) labsize(small))");
      options_.push_back("yscale(range(0.4 " + number_in_graph(y_high_) + "))");
    } else if (const std::string scale = scale_of(y_low_, y_high_); !scale.empty()) {
      options_.push_back("yscale(range(" + scale + "))");
    }
    if (y_categories_.empty() && panel_["y_absolute"].truth() && std::isfinite(y_from_)) {
      options_.push_back("ylabel(" + without_sign(y_from_, y_top_) + ")");
    }
    if (panel_["theme"].text() == "gray") {
      options_.push_back("plotregion(fcolor(\"235 235 235\"))");
    }
    options_.push_back("graphregion(fcolor(white))");
    options_.push_back("name(" + graph_ + ", replace)");
    if (nodraw_) {
      options_.push_back("nodraw");
    }
  }

  const Json& panel_;
  const std::string prefix_, graph_;
  std::string x_across_;  // the range of the x axis if a vertical line is beyond the data
  const bool nodraw_, opacity_, of_check_;
  Drawing& out_;
  std::vector<std::string> plots_, options_, categories_, y_categories_;
  double x_low_ = NONE, x_high_ = NONE, y_low_ = NONE, y_high_ = NONE, x_from_ = 0, x_to_ = 1, y_from_ = NONE, y_top_ = 1;
};

}  // namespace

std::string number_in_graph(double value) { return shortest(value); }

// One twoway per panel, named `name`, and for several panels a graph combine of them (then they are called name_1, name_2, ... and are not drawn by
// themselves). columns: how many parts of the figure are side by side.
Drawing draw(const std::vector<Json>& parts, const std::string& name, int columns, bool opacity, std::size_t first, bool of_check) {
  if (!is_name(name, 28)) {
    throw Fail(198, name + " is not a valid name for a graph (at most 28 characters)");
  }
  std::vector<const Json*> panels;
  bool stacked = false;
  for (const Json& part : parts) {
    const std::vector<Json>& its = part["panels"].items();
    stacked = stacked || its.size() > 1;
    for (const Json& panel : its) {
      panels.push_back(&panel);
    }
  }
  if (panels.empty()) {
    throw Fail(198, "the figure has no panels");
  }
  Drawing out;
  std::vector<std::string> names;
  const bool several = panels.size() > 1;
  for (std::size_t i = 0; i < panels.size(); i++) {
    names.push_back(several ? name + "_" + std::to_string(i + 1) : name);
    out.commands.push_back(Panel(*panels[i], "p" + std::to_string(first + i), names.back(), several, opacity, of_check, out).command());
  }
  if (several) {
    const int cols = stacked ? 1 : std::max(1, std::min(columns, static_cast<int>(panels.size())));
    out.commands.push_back("graph combine " + join(names) + ", cols(" + std::to_string(cols) + ") graphregion(fcolor(white)) name(" + name + ", replace)" +
                           (of_check && cols == 1 && panels.size() > 2 ? format(" xsize(6) ysize(%.10g) iscale(*0.8)", std::min(20.0, 2.2 * static_cast<double>(panels.size()))) : ""));
  }
  std::size_t length = 1;
  for (const Numbers& c : out.columns) {
    length = std::max(length, c.size());
  }
  for (Numbers& c : out.columns) {
    c.resize(length, NONE);
  }
  return out;
}
