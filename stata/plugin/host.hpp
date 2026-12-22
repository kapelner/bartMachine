// Stata's side of the plugin: the local macros and data of the commands, what they give back, and how they fail.
//
// A plugin can neither create a variable or a matrix, nor read value labels, nor run a command of Stata. So a command is a conversation between its ado
// file, the helper _bartmachine_run.ado and this plugin (all state between the calls is in Session):
//
//   version <version> from _bartmachine_load.ado: fails if the plugin is of another version
//   begin <command>   from the ado file: reads its local macros bm_... (Session::INPUTS)
//   run               from the helper, again and again: runs the command. The first time it asks for a variable that it was not given, it stops
//                     (NeedData) and names in bm_need all that it needs so far; the helper passes them, with the value labels as string variables, and runs it
//                     again. A command therefore changes nothing before it has all its data. bm_state is then "need", "create" or "failed"
//   matrix i, fill i  the name, size and names of the rows and columns of the i-th matrix of the results, which the helper makes; then its numbers
//   store             the numbers of the new variables, which the helper made
//   graph_command i   from bartmachine_graph.ado: the i-th command that draws the figure, in bm_command
//   finish            from the ado file: writes the results to its local macros bm_..., with bm_rc (0, or the code to exit with)
#ifndef BARTMACHINE_STATA_HOST_HPP
#define BARTMACHINE_STATA_HOST_HPP

#include <map>
#include <optional>
#include <set>
#include <stdexcept>
#include <string>
#include <vector>

// An error that the ado file reports with Stata's return code rc
struct Fail : std::runtime_error {
  Fail(int code, const std::string& message) : std::runtime_error(message), rc(code) {}
  int rc;
};
struct Break {};     // the Break key
struct NeedData {};  // see above

struct Matrix {
  std::string name;  // the temporary name that the ado file made
  std::vector<std::vector<double>> rows;
  std::vector<std::string> row_names, col_names;
};

struct NewVariables {
  std::vector<std::string> names;
  std::vector<std::vector<double>> columns;  // a number per row of rows; NaN and infinite: missing
  std::vector<int> rows;                     // the observations, from 0
  int num_obs = 0;                           // for an empty dataset: how many observations to make; 0: there are data
};

struct Column {
  bool is_text = false;
  std::vector<double> numbers;  // NaN for ., .a to .z
  std::vector<std::string> texts;
};

class Session {
 public:
  void begin(const std::string& command);
  void take_data();  // the variables of `run`, as bm_passed describes them
  void forget_data() { columns_.clear(); }

  // The local macro bm_<name> of the ado file, without the blanks around it; "" if it was not set
  const std::string& get(const std::string& name) const;
  std::vector<std::string> words(const std::string& name) const;
  double stata_version() const;

  // Data. need(): makes sure that these variables are there (and their value labels), or throws NeedData.
  void need(const std::vector<std::string>& variables, const std::vector<std::string>& with_labels = {});
  const Column& column(const std::string& variable);
  const Column* labels(const std::string& variable);  // its value labels as texts ("" where there is none), or null
  std::vector<int> selected(const std::string& touse);
  const std::vector<std::string>& needed() const { return needed_; }

  // Results
  void set(const std::string& name, const std::string& value) { outputs_[name] = value; }
  void set(const std::string& name, const char* value) { outputs_[name] = value; }
  void set(const std::string& name, double value);
  void add_matrix(const std::string& macro, std::vector<std::vector<double>> rows, const std::vector<std::string>& row_names,
                  const std::vector<std::string>& col_names);

  std::string command;
  int rc = 0;
  std::vector<Matrix> matrices;
  NewVariables variables;
  std::vector<std::string> announced;  // the variables that a command will make, so that the helper can refuse those that exist before the work
  const std::map<std::string, std::string>& outputs() const { return outputs_; }
  void clear_results();

 private:
  std::map<std::string, std::string> inputs_, outputs_;
  std::map<std::string, Column> columns_;  // "v:<variable>" and "l:<variable>"
  std::set<std::string> no_labels_;
  std::vector<std::string> needed_;
};

// Messages. A line is SMCL, as display's.
void say(const std::string& line = "");
void say_part(const std::string& text);
void say_error(const std::string& line);
bool break_pressed();
void set_local(const std::string& name, const std::string& value);
std::string get_local(const std::string& name);

std::string trim(const std::string& text);
std::vector<std::string> split_words(const std::string& text);
std::string join(const std::vector<std::string>& words, const std::string& between = " ");
std::string format(const char* form, ...);
bool is_name(const std::string& text, std::size_t longest = 32);
bool contains(const std::vector<std::string>& all, const std::string& one);
// Names for the rows or columns of a Stata matrix: letters, digits and _ only, at most 32 characters, all different
std::vector<std::string> stripe_names(const std::vector<std::string>& names);

// Files whose names are UTF-8, as Stata's are
bool file_exists(const std::string& path);
std::string read_file(const std::string& path);
void write_file(const std::string& path, const std::string& bytes);

Session& session();
void run_command(Session& s);                 // commands.cpp
std::string graph_command(std::size_t number);  // from 1: the commands that draw the figure of the last graph

#endif
