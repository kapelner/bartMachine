// A small JSON value: for the file beside a saved model, the descriptions of figures (bindings/plot/README.md), and the options of a fit by the engine's names.
#ifndef BARTMACHINE_STATA_JSON_HPP
#define BARTMACHINE_STATA_JSON_HPP

#include <string>
#include <utility>
#include <vector>

class Json {
 public:
  enum class Kind { null, boolean, integer, real, string, array, object };
  using Member = std::pair<std::string, Json>;

  Json() = default;
  Json(bool v) : kind_(Kind::boolean), number_(v ? 1 : 0) {}
  Json(int v) : kind_(Kind::integer), number_(v) {}
  Json(double v) : kind_(Kind::real), number_(v) {}
  Json(const char* v) : kind_(Kind::string), text_(v) {}
  Json(std::string v) : kind_(Kind::string), text_(std::move(v)) {}
  static Json array() { return Json(Kind::array); }
  static Json object() { return Json(Kind::object); }
  template <class T>
  static Json array_of(const std::vector<T>& values) {
    Json out = array();
    for (const T& v : values) {
      out.items_.push_back(Json(v));
    }
    return out;
  }
  static Json parse(const std::string& text);  // throws std::runtime_error
  std::string dump() const;

  bool is_null() const { return kind_ == Kind::null; }
  bool is_string() const { return kind_ == Kind::string; }
  bool is_array() const { return kind_ == Kind::array; }
  bool is_object() const { return kind_ == Kind::object; }
  bool is_number() const { return kind_ == Kind::integer || kind_ == Kind::real || kind_ == Kind::boolean; }
  bool truth() const { return is_number() && number_ != 0; }
  double number() const { return number_; }  // NaN for null
  const std::string& text() const { return text_; }
  const std::vector<Json>& items() const { return items_; }
  std::vector<Json>& items() { return items_; }
  std::vector<double> numbers() const;  // of an array: NaN for null
  std::vector<std::string> texts() const;
  bool has(const std::string& name) const { return find(name) != nullptr; }  // of an object, and not null
  const Json& operator[](const std::string& name) const;                     // null if there is none
  const std::vector<Member>& members() const { return members_; }
  void set(const std::string& name, Json value);  // of an object; keeps the place of a member that is there
  void erase(const std::string& name);

 private:
  explicit Json(Kind kind) : kind_(kind) {}
  const Json* find(const std::string& name) const;
  void write(std::string& out) const;
  friend class JsonParser;

  Kind kind_ = Kind::null;
  double number_ = __builtin_nan("");
  std::string text_;
  std::vector<Json> items_;
  std::vector<Member> members_;
};

// The shortest decimal text that reads back as the same double, as Python and R's %.17g-checked printing write it (100.0 as "100")
std::string shortest(double value);

#endif
