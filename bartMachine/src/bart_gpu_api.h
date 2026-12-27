#ifndef BARTMACHINE_GPU_API_H
#define BARTMACHINE_GPU_API_H

/* The C interface between the engine and the optional GPU library (gpu/ in the repository, compiled with AdaptiveCpp). The engine loads that
 * library at run time (bart_gpu.cpp), so it needs neither AdaptiveCpp nor a GPU to be built. No function throws or ends the process. */

#include <stdint.h>

#ifdef __cplusplus
extern "C" {
#endif

/* raised with every change of what follows; the engine uses only a library of its own version */
#define BART_GPU_API_VERSION 2

typedef struct {
  char name[256];
  char vendor[16];  /* nvidia, amd, intel, apple or other */
  char backend[16]; /* cuda, hip, metal, level_zero, opencl or vulkan */
  int32_t has_double;
  int32_t integrated; /* a GPU of the processor, slower than its cores for these kernels: used only if its vendor is asked for */
  int64_t memory; /* bytes */
} bart_gpu_device;

/* A split sends a record left if its code in the column is at most rank. Codes are not negative, and -1 stands for a missing value. */
typedef struct {
  int32_t column; /* 2 * column + (1 if missing values go right); -1 for a leaf */
  int32_t rank;
  int32_t left; /* the position of the left daughter among all nodes, the right one follows it; of a leaf: that of its value */
} bart_gpu_node;

typedef struct {
  int32_t num_samples, num_trees, num_columns;
  int64_t num_nodes, num_values;
  const int32_t* roots; /* num_samples * num_trees, by sample */
  /* of every tree, the position of the value of its first leaf; the others follow. Of a tree with the splits of the same tree in the sample before, as
   * most have, it is -1 - that position: a row then reaches the leaf with the same number as before, and need not go through the tree again */
  const int32_t* first_values;
  const bart_gpu_node* nodes;
  const double* values;
} bart_gpu_forest;

/* The class probabilities of a probit model. The trees of a sample are those of the first utility, then those of the second, and so on. */
typedef struct {
  int32_t num_utilities, num_classes; /* the same, or one class more: the last, whose utility is 0 */
  int32_t num_normals;                /* for correlated utilities: so many vectors of set_normals() per sample; 0: independent utilities */
  double below, above, step;          /* the grid of the integral for independent utilities, around the highest one */
  int32_t column, code;               /* this code instead of the rows' in this column; column -1: none */
} bart_gpu_classes;

/* How the sum of the trees becomes a response */
typedef struct {
  int32_t classification;
  double y_min, y_range;
} bart_gpu_response;

/* The functions that return int32_t return 0 if they succeeded; otherwise last_error() says what went wrong. codes: num_rows x num_columns,
 * by row. Sums are in double where the device has it, else in float. */
typedef struct {
  int32_t version;
  int32_t (*num_devices)(void); /* GPUs only, never the CPU */
  int32_t (*device)(int32_t index, bart_gpu_device* out);
  /* a forest on a device, with room for max_rows rows at once; null if that failed */
  void* (*open)(int32_t device, const bart_gpu_forest* forest, int32_t max_rows);
  void (*close)(void* session);
  /* sums: num_rows x num_samples, by sample: the sum of the trees */
  int32_t (*tree_sums)(void* session, const int32_t* codes, int32_t num_rows, double* sums);
  /* means: over the samples, of the standard normal distribution function of the sum. Only on devices with double */
  int32_t (*mean_probabilities)(void* session, const int32_t* codes, int32_t num_rows, double* means);
  /* out: num_rows x 4, by row: of the sums in ascending order those at the 4 places at, which count from 0
   * and may be equal; ascending places are fastest */
  int32_t (*order_statistics)(void* session, const int32_t* codes, int32_t num_rows, const int32_t* at, double* out);
  const char* (*last_error)(void);
  /* What follows needs double, and makes room for its rows itself: max_rows of open() may be 0. */
  /* For every sample, num_normals numbers of each utility, for all later calls of class_probabilities() */
  int32_t (*set_normals)(void* session, const double* normals, int64_t size);
  /* means: num_rows x num_classes, by class. Each may be null: draws, num_rows x num_samples x num_classes (by class, then by sample), and their sums over the rows,
   * num_samples x num_classes */
  int32_t (*class_probabilities)(void* session, const int32_t* codes, int32_t num_rows, const bart_gpu_classes* classes, double* means, double* draws, double* sums);
  /* The quantiles p[0] and p[1] of the equal mixture over the samples of normal distributions around the responses with these reciprocal standard deviations (num_samples).
   * start: the same quantiles of the standard normal distribution. ends: num_rows x 2, by end */
  int32_t (*prediction_intervals)(void* session, const int32_t* codes, int32_t num_rows, const bart_gpu_response* response, const double* precisions, const double* p,
                                  const double* start, double* ends);
  /* The differences between the responses at two sets of rows. draws: num_rows x num_samples, by sample. summaries: 10 x num_rows, by row: mean, standard deviation and the
   * 4 order statistics at the places at of the difference, and mean and standard deviation of the responses at the first and at the second set */
  int32_t (*effects)(void* session, const int32_t* codes_0, const int32_t* codes_1, int32_t num_rows, const bart_gpu_response* response, const int32_t* at, double* draws,
                     double* summaries);
  /* weights: num_star x num_rows, by row. For every pair of rows, the sum over these trees of counts / (the rows of codes in the leaf) if both are in one leaf */
  int32_t (*leaf_weights)(void* session, const int32_t* codes, int32_t num_rows, const int32_t* codes_star, int32_t num_star, const int32_t* trees, const double* counts,
                          int32_t num_trees, double* weights);
} bart_gpu_api;

/* what the library exports, under the name bart_gpu_get_api */
typedef const bart_gpu_api* (*bart_gpu_get_api_function)(void);

#ifdef __cplusplus
}
#endif

#endif
