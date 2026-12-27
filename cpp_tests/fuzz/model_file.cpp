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
  // what is written is what was read: a file of version 2 (bytes 8 to 15 of the file) has a single form. One of version 1 is
  // written in version 2, and one of version 3 may name entries in another order or have some that this version ignores: what is written then reads
  // back to a model that writes the same bytes again.
  std::size_t written = 0;
  require(bart_serialize(model, nullptr, &written) == BART_OK, "the size of the file");
  std::vector<unsigned char> bytes(written);
  require(bart_serialize(model, bytes.data(), &written) == BART_OK, "the bytes of the file");
  if (data[8] == 2) {
    require(written == size && std::equal(bytes.begin(), bytes.end(), data), "the bytes of the file");
  } else {
    bart_model* again = nullptr;
    require(bart_deserialize(bytes.data(), bytes.size(), &again) == BART_OK, "a file written again reads back");
    std::size_t written_again = 0;
    require(bart_serialize(again, nullptr, &written_again) == BART_OK && written_again == written, "the size of the file written again");
    std::vector<unsigned char> bytes_again(written_again);
    require(bart_serialize(again, bytes_again.data(), &written_again) == BART_OK && bytes_again == bytes, "the bytes of the file written again");
    bart_free(again);
  }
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
