#include "json.hpp"

#include <cmath>
#include <cstdio>
#include <cstdlib>
#include <stdexcept>

std::string shortest(double value) {
  char text[40];
  if (value == std::floor(value) && std::fabs(value) < 1e15) {
    std::snprintf(text, sizeof text, "%.0f", value == 0 ? 0.0 : value);
    return text;
  }
  for (int digits = 15; digits <= 17; digits++) {
    std::snprintf(text, sizeof text, "%.*g", digits, value);
    if (std::strtod(text, nullptr) == value) {
      break;
    }
  }
  return text;
}

const Json* Json::find(const std::string& name) const {
  for (const Member& m : members_) {
    if (m.first == name) {
      return m.second.is_null() ? nullptr : &m.second;
    }
  }
  return nullptr;
}

const Json& Json::operator[](const std::string& name) const {
  static const Json none;
  const Json* found = find(name);
  return found != nullptr ? *found : none;
}

void Json::set(const std::string& name, Json value) {
  for (Member& m : members_) {
    if (m.first == name) {
      m.second = std::move(value);
      return;
    }
  }
  members_.emplace_back(name, std::move(value));
}

void Json::erase(const std::string& name) {
  for (std::size_t i = 0; i < members_.size(); i++) {
    if (members_[i].first == name) {
      members_.erase(members_.begin() + static_cast<std::ptrdiff_t>(i));
      return;
    }
  }
}

std::vector<double> Json::numbers() const {
  std::vector<double> out;
  out.reserve(items_.size());
  for (const Json& v : items_) {
    out.push_back(v.is_number() ? v.number_ : std::nan(""));
  }
  return out;
}

std::vector<std::string> Json::texts() const {
  std::vector<std::string> out;
  for (const Json& v : items_) {
    out.push_back(v.text_);
  }
  return out;
}

static void write_text(const std::string& text, std::string& out) {
  out += '"';
  for (const char c : text) {
    const unsigned char u = static_cast<unsigned char>(c);
    if (c == '"' || c == '\\') {
      out += '\\';
      out += c;
    } else if (u < 0x20) {
      char code[8];
      std::snprintf(code, sizeof code, "\\u%04x", u);
      out += code;
    } else {
      out += c;
    }
  }
  out += '"';
}

void Json::write(std::string& out) const {
  switch (kind_) {
    case Kind::null: out += "null"; break;
    case Kind::boolean: out += number_ != 0 ? "true" : "false"; break;
    case Kind::integer: out += shortest(number_); break;
    case Kind::real:
      if (!std::isfinite(number_)) {
        out += "null";
      } else {
        const std::string text = shortest(number_);
        out += text;
        if (text.find_first_of(".e") == std::string::npos) {
          out += ".0";  // a real number stays one
        }
      }
      break;
    case Kind::string: write_text(text_, out); break;
    case Kind::array:
      out += '[';
      for (std::size_t i = 0; i < items_.size(); i++) {
        out += i > 0 ? ", " : "";
        items_[i].write(out);
      }
      out += ']';
      break;
    case Kind::object:
      out += '{';
      for (std::size_t i = 0; i < members_.size(); i++) {
        out += i > 0 ? ", " : "";
        write_text(members_[i].first, out);
        out += ": ";
        members_[i].second.write(out);
      }
      out += '}';
      break;
  }
}

std::string Json::dump() const {
  std::string out;
  write(out);
  return out;
}

class JsonParser {
 public:
  explicit JsonParser(const std::string& text) : at_(text.c_str()), end_(text.c_str() + text.size()) {}
  Json whole() {
    Json out = value(0);
    blanks();
    if (at_ != end_) {
      fail();
    }
    return out;
  }

 private:
  [[noreturn]] static void fail() { throw std::runtime_error("not valid JSON"); }
  void blanks() {
    while (at_ < end_ && (*at_ == ' ' || *at_ == '\n' || *at_ == '\t' || *at_ == '\r')) {
      at_++;
    }
  }
  bool take(char c) {
    blanks();
    if (at_ < end_ && *at_ == c) {
      at_++;
      return true;
    }
    return false;
  }
  bool word(const char* w) {
    const char* p = at_;
    while (*w != 0) {
      if (p >= end_ || *p++ != *w++) {
        return false;
      }
    }
    at_ = p;
    return true;
  }
  unsigned hex() {
    unsigned code = 0;
    for (int i = 0; i < 4; i++) {
      if (at_ >= end_) {
        fail();
      }
      const char c = *at_++;
      const int digit = c >= '0' && c <= '9' ? c - '0' : c >= 'a' && c <= 'f' ? c - 'a' + 10 : c >= 'A' && c <= 'F' ? c - 'A' + 10 : -1;
      if (digit < 0) {
        fail();
      }
      code = 16 * code + static_cast<unsigned>(digit);
    }
    return code;
  }
  static void utf8(unsigned code, std::string& out) {
    if (code < 0x80) {
      out += static_cast<char>(code);
    } else if (code < 0x800) {
      out += static_cast<char>(0xC0 | (code >> 6));
      out += static_cast<char>(0x80 | (code & 0x3F));
    } else if (code < 0x10000) {
      out += static_cast<char>(0xE0 | (code >> 12));
      out += static_cast<char>(0x80 | ((code >> 6) & 0x3F));
      out += static_cast<char>(0x80 | (code & 0x3F));
    } else {
      out += static_cast<char>(0xF0 | (code >> 18));
      out += static_cast<char>(0x80 | ((code >> 12) & 0x3F));
      out += static_cast<char>(0x80 | ((code >> 6) & 0x3F));
      out += static_cast<char>(0x80 | (code & 0x3F));
    }
  }
  std::string string() {
    std::string out;
    while (true) {
      if (at_ >= end_) {
        fail();
      }
      const char c = *at_++;
      if (c == '"') {
        return out;
      }
      if (c != '\\') {
        out += c;
        continue;
      }
      if (at_ >= end_) {
        fail();
      }
      switch (const char e = *at_++) {
        case 'n': out += '\n'; break;
        case 't': out += '\t'; break;
        case 'r': out += '\r'; break;
        case 'b': out += '\b'; break;
        case 'f': out += '\f'; break;
        case 'u': {
          unsigned code = hex();
          if (code >= 0xD800 && code < 0xDC00 && word("\\u")) {
            code = 0x10000 + ((code - 0xD800) << 10) + (hex() - 0xDC00);
          }
          utf8(code, out);
          break;
        }
        default: out += e;
      }
    }
  }
  Json value(int depth) {
    if (depth > 100) {
      fail();
    }
    blanks();
    if (at_ >= end_) {
      fail();
    }
    if (take('"')) {
      return Json(string());
    }
    if (take('[')) {
      Json out = Json::array();
      if (take(']')) {
        return out;
      }
      do {
        out.items_.push_back(value(depth + 1));
      } while (take(','));
      if (!take(']')) {
        fail();
      }
      return out;
    }
    if (take('{')) {
      Json out = Json::object();
      if (take('}')) {
        return out;
      }
      do {
        if (!take('"')) {
          fail();
        }
        std::string name = string();
        if (!take(':')) {
          fail();
        }
        out.members_.emplace_back(std::move(name), value(depth + 1));
      } while (take(','));
      if (!take('}')) {
        fail();
      }
      return out;
    }
    if (word("null") || word("NaN")) {
      return {};
    }
    if (word("true")) {
      return Json(true);
    }
    if (word("false")) {
      return Json(false);
    }
    char* after = nullptr;
    const double number = std::strtod(at_, &after);  // the text ends with a 0 byte
    if (after == at_ || after > end_) {
      fail();
    }
    bool whole = true;
    for (const char* p = at_; p < after; p++) {
      whole = whole && ((*p >= '0' && *p <= '9') || *p == '-');
    }
    at_ = after;
    Json out(number);
    out.kind_ = whole ? Json::Kind::integer : Json::Kind::real;
    return out;
  }

  const char* at_;
  const char* const end_;
};

Json Json::parse(const std::string& text) { return JsonParser(text).whole(); }
