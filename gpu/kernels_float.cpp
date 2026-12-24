// the kernels without any double, for Apple GPUs and those of Intel that have none
#define BART_REAL float
#define BART_HAS_DOUBLE 0
#define BART_NEW_SESSION new_session_float
#include "kernels.h"
