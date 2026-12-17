// Arbitrary bytes as a model file: they must be refused, or give a model that can be used
#include "bart.h"

#include "fuzz_input.h"

#include <string>

extern "C" int LLVMFuzzerTestOneInput(const std::uint8_t* data, std::size_t size) {
  bart_model* model = nullptr;
  if (bart_deserialize(data, size, &model) != BART_OK) {
    require(model == nullptr, "a refused file gives no model");
    return 0;
  }
  const int samples = bart_num_samples(model), p = bart_num_features(model);
  std::vector<std::int32_t> counts(static_cast<std::size_t>(samples) * p), pairs(static_cast<std::size_t>(p) * p);
  require(bart_split_counts(model, counts.data()) == BART_OK && bart_interaction_counts(model, pairs.data()) == BART_OK, "its trees can be read");
  double convergence[3];
  bart_convergence(model, convergence);
  // what is written is what was read
  std::size_t written = 0;
  require(bart_serialize(model, nullptr, &written) == BART_OK && written == size, "the size of the file");
  std::vector<unsigned char> bytes(written);
  require(bart_serialize(model, bytes.data(), &written) == BART_OK && std::equal(bytes.begin(), bytes.end(), data), "the bytes of the file");
  // data of one column that may or may not fit
  const double number = 0.5;
  bart_table* table = bart_table_new(1);
  bart_table_add_numbers(table, "x", &number);
  double mean;
  bart_predict(model, table, 1, &mean);
  bart_table_free(table);
  bart_free(model);
  return 0;
}
