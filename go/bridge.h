#ifndef BART_GO_BRIDGE_H
#define BART_GO_BRIDGE_H

#include "bart.h"

/* The progress function that calls the Go function of the cgo.Handle to which user points */
bart_progress bart_go_progress(void);
/* bart_set_stop(), which returns the flag that this thread had before */
const bart_stop* bart_go_set_stop(const bart_stop* stop);

#endif
